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
        if (name.equals("META-INF/MANIFEST.MF") || name.equals("module-info.class")) {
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
                throw new IllegalArgumentException("duplicate class entry " + name + " from " + previous.origin() + " and " + origin);
            }
            if (!java.util.Arrays.equals(previous.bytes(), bytes)) {
                throw new IllegalArgumentException("duplicate entry with differing bytes " + name + " from " + previous.origin() + " and " + origin);
            }
            return;
        }
        entries.put(name, new InputEntry(name, bytes, origin));
    }
}
