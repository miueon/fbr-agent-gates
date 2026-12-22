import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

public final class DeterministicJar {

    private static final Instant FIXED_TIME = Instant.parse("1980-01-01T00:00:00Z");

    private static final Map<String, Integer> SKIPPED_MODULE_INFO = new TreeMap<>();
    private static final Map<String, Integer> RELOCATED_LICENSE_NOTICE = new TreeMap<>();
    private static final List<String> DUPLICATE_ANNOTATION_CLASS_CENSUS = new ArrayList<>();
    private static final List<String> DUPLICATE_MAVEN_CENSUS = new ArrayList<>();
    private static final String PURE_KIND_ENTRY = "org/checkerframework/dataflow/qual/Pure$Kind.class";

    private record InputEntry(String name, byte[] bytes, String origin) {}

    public static void main(String[] args) throws Exception {
        if (args.length < 3) {
            System.err.println("usage: DeterministicJar <out.jar> <mainClass> <input-dir-or-jar>...");
            System.exit(2);
        }
        Path out = Path.of(args[0]);
        String mainClass = args[1];
        List<Path> inputs = new ArrayList<>();
        for (int i = 2; i < args.length; i++) {
            inputs.add(Path.of(args[i]));
        }
        try {
            pack(out, mainClass, inputs);
        } catch (IllegalArgumentException e) {
            System.err.println("DeterministicJar: " + e.getMessage());
            System.exit(1);
        }
    }

    private static void pack(Path out, String mainClass, List<Path> inputs) throws Exception {
        Map<String, InputEntry> entries = new LinkedHashMap<>();
        Map<String, TreeSet<String>> services = new TreeMap<>();
        for (Path input : inputs) {
            if (!Files.exists(input)) {
                throw new IllegalArgumentException("input does not exist: " + input);
            }
            if (Files.isDirectory(input)) {
                List<Path> files = new ArrayList<>();
                try (Stream<Path> walk = Files.walk(input)) {
                    walk.filter(Files::isRegularFile).sorted().forEach(files::add);
                }
                for (Path file : files) {
                    String name = input.relativize(file).toString().replace('\\', '/');
                    add(entries, services, name, Files.readAllBytes(file), input.toString());
                }
            } else {
                try (ZipFile zip = new ZipFile(input.toFile())) {
                    Enumeration<? extends ZipEntry> enumeration = zip.entries();
                    while (enumeration.hasMoreElements()) {
                        ZipEntry entry = enumeration.nextElement();
                        if (entry.isDirectory()) {
                            continue;
                        }
                        byte[] bytes;
                        try (InputStream in = zip.getInputStream(entry)) {
                            bytes = in.readAllBytes();
                        }
                        add(entries, services, entry.getName(), bytes, input.toString());
                    }
                }
            }
        }
        for (Map.Entry<String, TreeSet<String>> service : services.entrySet()) {
            if (!service.getValue().isEmpty()) {
                String body = String.join("\n", service.getValue()) + "\n";
                entries.put(service.getKey(), new InputEntry(service.getKey(), body.getBytes(StandardCharsets.UTF_8), "merged service descriptor"));
            }
        }
        String manifest = "Manifest-Version: 1.0.0\r\nMain-Class: " + mainClass + "\r\nCreated-By: fbr-agent-gates DeterministicJar\r\n\r\n";
        Map<String, byte[]> sorted = new TreeMap<>();
        for (Map.Entry<String, InputEntry> e : entries.entrySet()) {
            sorted.put(e.getKey(), e.getValue().bytes());
        }
        if (out.getParent() != null) {
            Files.createDirectories(out.getParent());
        }
        try (OutputStream fos = Files.newOutputStream(out); ZipOutputStream zip = new ZipOutputStream(fos)) {
            writeEntry(zip, "META-INF/MANIFEST.MF", manifest.getBytes(StandardCharsets.UTF_8));
            for (Map.Entry<String, byte[]> e : sorted.entrySet()) {
                writeEntry(zip, e.getKey(), e.getValue());
            }
        }
        System.out.println("DeterministicJar: wrote " + out + " (" + sorted.size() + " entries)");
        printCounts("skipped module-info descriptors", SKIPPED_MODULE_INFO);
        printCounts("relocated license/notice entries", RELOCATED_LICENSE_NOTICE);
        printCensus("duplicate annotation class entries resolved (smallest artifact wins)", DUPLICATE_ANNOTATION_CLASS_CENSUS);
        printCensus("duplicate maven metadata entries resolved (smallest artifact wins)", DUPLICATE_MAVEN_CENSUS);
    }

    private static void writeEntry(ZipOutputStream zip, String name, byte[] bytes) throws IOException {
        ZipEntry entry = new ZipEntry(name);
        entry.setLastModifiedTime(FileTime.from(FIXED_TIME));
        entry.setMethod(ZipEntry.DEFLATED);
        zip.putNextEntry(entry);
        zip.write(bytes);
        zip.closeEntry();
    }

    private static void add(Map<String, InputEntry> entries, Map<String, TreeSet<String>> services, String name, byte[] bytes, String origin) {
        if (name.equals("META-INF/MANIFEST.MF")) {
            return;
        }
        if (name.equals("module-info.class")
                || (name.startsWith("META-INF/versions/") && name.endsWith("/module-info.class"))) {
            SKIPPED_MODULE_INFO.merge(artifactName(origin), 1, Integer::sum);
            return;
        }
        if ((name.startsWith("META-INF/") && (name.endsWith(".SF") || name.endsWith(".RSA") || name.endsWith(".DSA")))
                || name.endsWith(".SF") || name.endsWith(".RSA") || name.endsWith(".DSA")) {
            return;
        }
        if (name.startsWith("META-INF/services/")) {
            TreeSet<String> lines = services.computeIfAbsent(name, k -> new TreeSet<>());
            for (String line : new String(bytes, StandardCharsets.UTF_8).split("\n")) {
                String trimmed = line.strip();
                if (!trimmed.isEmpty() && !trimmed.startsWith("#")) {
                    lines.add(trimmed);
                }
            }
            return;
        }
        InputEntry previous = entries.get(name);
        if (previous != null) {
            if (name.endsWith(".class")) {
                if (resolveDuplicateClass(entries, name, previous, bytes, origin)) {
                    return;
                }
                throw new IllegalArgumentException("duplicate class entry " + name + " from " + previous.origin() + " and " + origin);
            }
            if (name.startsWith("META-INF/maven/")) {
                resolveDuplicateMaven(entries, name, previous, bytes, origin);
                return;
            }
            if (!java.util.Arrays.equals(previous.bytes(), bytes)) {
                if (isLicenseOrNoticeEntry(name)) {
                    relocateLicenseOrNotice(entries, name, bytes, origin);
                    return;
                }
                throw new IllegalArgumentException("duplicate entry with differing bytes " + name + " from " + previous.origin() + " and " + origin);
            }
            return;
        }
        entries.put(name, new InputEntry(name, bytes, origin));
    }

    private static boolean resolveDuplicateClass(Map<String, InputEntry> entries, String name, InputEntry previous, byte[] bytes, String origin) {
        Integer previousFlags = classAccessFlags(previous.bytes());
        Integer incomingFlags = classAccessFlags(bytes);
        if (previousFlags == null || incomingFlags == null) {
            return false;
        }
        boolean bothAnnotations = (previousFlags & 0x2000) != 0 && (incomingFlags & 0x2000) != 0;
        boolean exactPureKind = name.equals(PURE_KIND_ENTRY) && (previousFlags & 0x4000) != 0 && (incomingFlags & 0x4000) != 0;
        if (!bothAnnotations && !exactPureKind) {
            return false;
        }
        String previousArtifact = artifactName(previous.origin());
        String incomingArtifact = artifactName(origin);
        String winner;
        String loser;
        if (incomingArtifact.compareTo(previousArtifact) < 0) {
            entries.put(name, new InputEntry(name, bytes, origin));
            winner = incomingArtifact;
            loser = previousArtifact;
        } else {
            winner = previousArtifact;
            loser = incomingArtifact;
        }
        DUPLICATE_ANNOTATION_CLASS_CENSUS.add("entry=" + name + " winner=" + winner + " loser=" + loser + " flags=" + hexFlags(previousFlags) + "/" + hexFlags(incomingFlags));
        return true;
    }

    private static void resolveDuplicateMaven(Map<String, InputEntry> entries, String name, InputEntry previous, byte[] bytes, String origin) {
        String previousArtifact = artifactName(previous.origin());
        String incomingArtifact = artifactName(origin);
        String winner;
        String loser;
        if (incomingArtifact.compareTo(previousArtifact) < 0) {
            entries.put(name, new InputEntry(name, bytes, origin));
            winner = incomingArtifact;
            loser = previousArtifact;
        } else {
            winner = previousArtifact;
            loser = incomingArtifact;
        }
        DUPLICATE_MAVEN_CENSUS.add("entry=" + name + " winner=" + winner + " loser=" + loser);
    }

    private static String hexFlags(int flags) {
        return String.format("0x%04x", flags);
    }

    private static Integer classAccessFlags(byte[] bytes) {
        try {
            if (bytes.length < 10) {
                return null;
            }
            if ((bytes[0] & 0xff) != 0xca || (bytes[1] & 0xff) != 0xfe || (bytes[2] & 0xff) != 0xba || (bytes[3] & 0xff) != 0xbe) {
                return null;
            }
            int constantPoolCount = ((bytes[8] & 0xff) << 8) | (bytes[9] & 0xff);
            int index = 10;
            int slot = 1;
            while (slot < constantPoolCount) {
                if (index >= bytes.length) {
                    return null;
                }
                int tag = bytes[index] & 0xff;
                index++;
                switch (tag) {
                    case 1 -> {
                        if (index + 2 > bytes.length) return null;
                        int length = ((bytes[index] & 0xff) << 8) | (bytes[index + 1] & 0xff);
                        index += 2 + length;
                    }
                    case 4, 5 -> { index += 8; slot++; }
                    case 3, 6, 9, 10, 11, 12, 17, 18 -> index += 4;
                    case 7, 8, 16, 19, 20 -> index += 2;
                    case 15 -> index += 3;
                    default -> { return null; }
                }
                if (index > bytes.length) {
                    return null;
                }
                slot++;
            }
            if (index + 2 > bytes.length) {
                return null;
            }
            return ((bytes[index] & 0xff) << 8) | (bytes[index + 1] & 0xff);
        } catch (RuntimeException e) {
            return null;
        }
    }

    private static void printCensus(String label, List<String> census) {
        if (census.isEmpty()) return;
        System.out.println("DeterministicJar: " + label + " total=" + census.size());
        for (String line : census) {
            System.out.println("DeterministicJar: " + line);
        }
    }

    private static boolean isLicenseOrNoticeEntry(String name) {
        return !name.endsWith(".class")
                && (name.startsWith("META-INF/LICENSE") || name.startsWith("META-INF/NOTICE"));
    }

    private static void relocateLicenseOrNotice(Map<String, InputEntry> entries, String name, byte[] bytes, String origin) {
        String artifact = artifactName(origin);
        String target = "META-INF/licenses/" + artifact + "/" + name;
        InputEntry relocated = entries.get(target);
        if (relocated == null) {
            entries.put(target, new InputEntry(target, bytes, origin));
            RELOCATED_LICENSE_NOTICE.merge(artifact + "!" + name, 1, Integer::sum);
        } else if (!java.util.Arrays.equals(relocated.bytes(), bytes)) {
            throw new IllegalArgumentException("duplicate entry with differing bytes " + target + " from " + relocated.origin() + " and " + origin);
        }
    }

    private static String artifactName(String origin) {
        Path path = Path.of(origin);
        return path.getFileName() == null ? origin : path.getFileName().toString();
    }

    private static void printCounts(String label, Map<String, Integer> counts) {
        if (counts.isEmpty()) return;
        StringBuilder text = new StringBuilder();
        for (Map.Entry<String, Integer> entry : counts.entrySet()) {
            if (text.length() != 0) text.append(", ");
            text.append(entry.getKey()).append('=').append(entry.getValue());
        }
        System.out.println("DeterministicJar: " + label + " " + text);
    }
}
