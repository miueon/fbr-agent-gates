import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

class tracker {
    static final Set<String> STATUS_PRD = Set.of("proposed", "active", "blocked", "done", "wontfix");
    static final Set<String> STATUS_ISSUE = Set.of("proposed", "needs-info", "ready-for-agent", "ready-for-human", "in-progress", "done", "wontfix");
    static final String SCHEMA_LEGACY = "gates.meta/v1";
    static final String SCHEMA_NEW = "herdr.meta/v1";

    // Minimal-AX dual-schema rule: archived documents (path under /archive/)
    // keep the legacy schema and legacy sections unread-for-template; live
    // documents migrate to the new schema and new-template requirements.
    // Any other schema value is rejected in both classes.
    static boolean isArchivedPath(Path p) {
        return p != null && p.toString().replace('\\', '/').contains("/archive/");
    }
    // Schema classification is by path only: archived documents require the
    // legacy schema; non-archived documents require herdr.meta/v1 regardless
    // of status, so a document that closes after migration never needs a
    // schema rewrite. Closed live herdr docs stay herdr; closed live legacy
    // docs (pre-migration history at the live path, e.g. PRD-9/#045-052) keep
    // their recorded schema and are not forced into new-template sections.
    static boolean schemaOk(Doc d) {
        String s = get(d, "schema");
        if (isArchivedPath(d.file)) return SCHEMA_LEGACY.equals(s);
        String st = get(d, "status");
        boolean closed = "done".equals(st) || "wontfix".equals(st);
        if (!closed) return SCHEMA_NEW.equals(s);
        return SCHEMA_NEW.equals(s) || SCHEMA_LEGACY.equals(s);
    }
    static String schemaExpected(Doc d) {
        if (isArchivedPath(d.file)) return SCHEMA_LEGACY;
        String st = get(d, "status");
        boolean closed = "done".equals(st) || "wontfix".equals(st);
        return closed ? (SCHEMA_NEW + " or " + SCHEMA_LEGACY) : SCHEMA_NEW;
    }
    static boolean legacyClass(Doc d) {
        return isArchivedPath(d.file);
    }

    static Path cwd;
    static Path docsDir;
    static Path codeRoot;
    static List<String> errors = new ArrayList<>();

    static final class Doc {
        Path file;
        boolean archived;
        int number;
        boolean folderForm;
        Map<String, String> fm = new LinkedHashMap<>();
        String text = "";
        String rel() {
            Path base = codeRoot != null ? codeRoot : docsDir.getParent();
            return base.relativize(file).toString();
        }
    }

    public static void main(String[] args) {
        int code = run(args);
        if (code != 0) System.exit(code);
    }

    static int run(String[] args) {
        try {
            cwd = Path.of("").toAbsolutePath();
            locateDocs();
            if (args.length == 0) {
                System.err.println("usage: tracker.java check|next <slug> <wave>|roadmap");
                return 2;
            }
            return switch (args[0]) {
                case "check" -> cmdCheck();
                case "roadmap" -> cmdRoadmap();
                case "next" -> cmdNext(args);
                default -> {
                    System.err.println("tracker FAIL: unknown command " + args[0]);
                    yield 2;
                }
            };
        } catch (Fail e) {
            System.out.println("tracker FAIL: " + e.getMessage());
            return 1;
        } catch (IOException e) {
            System.out.println("tracker FAIL: " + e.getMessage());
            return 1;
        }
    }

    static final class Fail extends Exception {
        private static final long serialVersionUID = 1L;

        Fail(String m) { super(m); }
    }

    static void locateDocs() throws Fail {
        for (Path p = cwd; p != null; p = p.getParent()) {
            Path asCode = p.resolve("docs");
            if (Files.isDirectory(asCode.resolve("prd")) && Files.isDirectory(asCode.resolve("issues"))) {
                docsDir = asCode; codeRoot = p; return;
            }
            if (Files.isDirectory(p.resolve("prd")) && Files.isDirectory(p.resolve("issues"))) {
                docsDir = p; codeRoot = p.getParent(); return;
            }
        }
        throw new Fail("docs/ tree not found from " + cwd);
    }
    static List<Doc> discoverPrds() throws IOException {
        List<Doc> out = new ArrayList<>();
        collectPrds(docsDir.resolve("prd"), false, out);
        collectPrds(docsDir.resolve("prd/archive"), true, out);
        return out;
    }

    static void collectPrds(Path dir, boolean archived, List<Doc> out) throws IOException {
        if (!Files.isDirectory(dir)) return;
        Pattern flat = Pattern.compile("^PRD-(\\d+)\\.md$");
        Pattern folder = Pattern.compile("^PRD-(\\d+)$");
        try (var s = Files.list(dir)) {
            for (Path p : s.sorted().toList()) {
                String name = p.getFileName().toString();
                Matcher mf = flat.matcher(name);
                Matcher md = folder.matcher(name);
                if (mf.matches() && Files.isRegularFile(p)) {
                    out.add(doc(p, archived, Integer.parseInt(mf.group(1)), false));
                } else if (md.matches() && Files.isDirectory(p)) {
                    Path f = p.resolve("PRD.md");
                    if (Files.isRegularFile(f)) out.add(doc(f, archived, Integer.parseInt(md.group(1)), true));
                }
            }
        }
    }
    static List<Doc> discoverIssues() throws IOException {
        List<Doc> out = new ArrayList<>();
        collectIssues(docsDir.resolve("issues"), false, out);
        collectIssues(docsDir.resolve("issues/archive"), true, out);
        return out;
    }

    static void collectIssues(Path dir, boolean archived, List<Doc> out) throws IOException {
        if (!Files.isDirectory(dir)) return;
        Pattern flat = Pattern.compile("^(\\d+)-[^/]+\\.md$");
        Pattern folder = Pattern.compile("^(\\d+)-[^/]+$");
        try (var s = Files.list(dir)) {
            for (Path p : s.sorted().toList()) {
                String name = p.getFileName().toString();
                Matcher mf = flat.matcher(name);
                Matcher md = folder.matcher(name);
                if (mf.matches() && Files.isRegularFile(p)) {
                    out.add(doc(p, archived, Integer.parseInt(mf.group(1)), false));
                } else if (md.matches() && Files.isDirectory(p)) {
                    Path f = p.resolve("ISSUE.md");
                    if (Files.isRegularFile(f)) out.add(doc(f, archived, Integer.parseInt(md.group(1)), true));
                }
            }
        }
    }

    static Doc doc(Path p, boolean archived, int number, boolean folderForm) throws IOException {
        Doc d = new Doc();
        d.file = p; d.archived = archived; d.number = number; d.folderForm = folderForm;
        d.text = Files.readString(p, StandardCharsets.UTF_8);
        d.fm = parseFrontmatter(d.text, d);
        return d;
    }
    static Map<String, String> parseFrontmatter(String text, Doc d) {
        Map<String, String> fm = new LinkedHashMap<>();
        if (!text.startsWith("---")) { err(d, "missing frontmatter"); return fm; }
        String[] lines = text.split("\\R", -1);
        int end = -1;
        for (int i = 1; i < lines.length; i++) if (lines[i].trim().equals("---")) { end = i; break; }
        if (end < 0) { err(d, "unterminated frontmatter"); return fm; }
        for (int i = 1; i < end; i++) {
            String line = lines[i];
            int c = line.indexOf(':');
            if (c <= 0) continue;
            String k = line.substring(0, c).trim();
            String v = line.substring(c + 1).trim();
            if (v.length() >= 2 && v.startsWith("\"") && v.endsWith("\"")) v = v.substring(1, v.length() - 1);
            fm.put(k, v);
        }
        return fm;
    }

    static String get(Doc d, String k) { return d.fm.get(k); }
    static boolean hasKey(Doc d, String k) { return d.fm.containsKey(k); }
    static List<String> listVal(Doc d, String k) {
        List<String> out = new ArrayList<>();
        String v = get(d, k);
        if (v == null || v.isBlank()) return out;
        String t = v.trim();
        if (t.startsWith("[") && t.endsWith("]")) t = t.substring(1, t.length() - 1).trim();
        if (t.isBlank()) return out;
        for (String part : t.split(",")) {
            String x = part.trim();
            if (x.length() >= 2 && x.startsWith("\"") && x.endsWith("\"")) x = x.substring(1, x.length() - 1);
            if (!x.isBlank()) out.add(x);
        }
        return out;
    }
    static Integer intVal(Doc d, String k) {
        String v = get(d, k);
        if (v == null) return null;
        try { return Integer.valueOf(v.trim()); } catch (NumberFormatException e) { return null; }
    }
    static void err(Doc d, String msg) { errors.add((d == null ? "?" : d.rel()) + ": " + msg); }
    static void err(String msg) { errors.add(msg); }
    static List<String> requiredPrdSections() throws IOException {
        List<String> out = new ArrayList<>();
        Path t = docsDir.resolve("prd/TEMPLATE.md");
        if (!Files.isRegularFile(t)) return out;
        for (String line : Files.readString(t, StandardCharsets.UTF_8).split("\\R")) {
            if (!line.startsWith("## ")) continue;
            String h = line.substring(3).trim();
            boolean optional = h.contains("<!--") && h.contains("optional");
            int c = h.indexOf(" <!--");
            if (c >= 0) h = h.substring(0, c).trim();
            if (!optional) out.add(h);
        }
        return out;
    }

    static String sectionText(String text, String heading) {
        String marker = "## " + heading;
        String[] lines = text.split("\\R", -1);
        StringBuilder sb = new StringBuilder();
        boolean inside = false;
        for (String line : lines) {
            if (line.startsWith(marker)) { inside = true; continue; }
            if (inside && line.startsWith("## ")) break;
            if (inside) sb.append(line).append("\n");
        }
        return sb.toString();
    }

    static boolean hasSection(String text, String heading) {
        for (String line : text.split("\\R")) if (line.trim().equals("## " + heading)) return true;
        return false;
    }

    static List<String> csvRow(String line) {
        List<String> out = new ArrayList<>();
        StringBuilder cur = new StringBuilder();
        boolean quoted = false;
        for (int i = 0; i < line.length(); i++) {
            char ch = line.charAt(i);
            if (quoted) {
                if (ch == '"' && i + 1 < line.length() && line.charAt(i + 1) == '"') { cur.append('"'); i++; }
                else if (ch == '"') quoted = false;
                else cur.append(ch);
            } else if (ch == '"') quoted = true;
            else if (ch == ',') { out.add(cur.toString()); cur.setLength(0); }
            else cur.append(ch);
        }
        out.add(cur.toString());
        return out;
    }
    static int cmdCheck() throws IOException {
        errors.clear();
        List<Doc> prds = discoverPrds();
        List<Doc> issues = discoverIssues();
        Map<Integer, Doc> prdByWave = new TreeMap<>();
        Map<Integer, Doc> issueByNumber = new TreeMap<>();
        for (Doc d : prds) {
            Doc prev = prdByWave.get(d.number);
            if (prev != null) err(d, "duplicate PRD wave " + d.number + " (also " + prev.rel() + "); flat and folder forms must not coexist");
            else prdByWave.put(d.number, d);
        }
        for (Doc d : issues) {
            Doc prev = issueByNumber.get(d.number);
            if (prev != null) err(d, "duplicate issue number " + d.number + " (also " + prev.rel() + ")");
            else issueByNumber.put(d.number, d);
        }
        for (Doc d : prds) checkPrd(d, prdByWave, issueByNumber);
        for (Doc d : issues) checkIssue(d, prdByWave, issueByNumber);
        checkCycles(prdByWave, "prd:", "PRD");
        checkCycles(issueByNumber, "issue:", "issue");
        checkRoadmapFresh(prds, issues);
        checkParentGit();
        if (!errors.isEmpty()) {
            for (String e : errors) System.out.println("tracker FAIL: " + e);
            return 1;
        }
        System.out.println("tracker ok: " + prdByWave.size() + " prds, " + issueByNumber.size() + " issues, roadmap fresh");
        return 0;
    }
    static void checkPrd(Doc d, Map<Integer, Doc> prdByWave, Map<Integer, Doc> issueByNumber) throws IOException {
        for (String k : List.of("schema", "wave", "title", "status", "opened", "blocked_by"))
            if (!hasKey(d, k)) err(d, "missing frontmatter key " + k);
        if (!schemaOk(d)) err(d, "frontmatter schema must be " + schemaExpected(d));
        Integer w = intVal(d, "wave");
        if (w == null || w.intValue() != d.number) err(d, "frontmatter wave disagrees with path PRD-" + d.number);
        String status = get(d, "status");
        if (status == null || !STATUS_PRD.contains(status)) err(d, "unknown status " + status);
        String closed = get(d, "closed");
        boolean hasClosed = closed != null && !closed.isBlank();
        if ("done".equals(status) && !hasClosed) err(d, "status done requires closed date");
        if (hasClosed && !List.of("done", "wontfix").contains(status)) err(d, "closed present while status is " + status);
        if (d.archived && !"done".equals(status)) err(d, "archived PRD must be done");
        for (String ref : listVal(d, "blocked_by")) {
            Integer n = parseRef(ref, "prd:");
            if (n == null) { err(d, "malformed blocked_by entry " + ref); continue; }
            if (n.intValue() == d.number) err(d, "blocked_by self-edge prd:" + n);
            else if (!prdByWave.containsKey(n)) err(d, "blocked_by " + ref + " does not resolve");
        }
        if (!legacyClass(d) && !"done".equals(status) && !"wontfix".equals(status)) {
            for (String sec : requiredPrdSections()) {
                if (!hasSection(d.text, sec)) err(d, "live PRD missing required section ## " + sec);
            }
            checkMilestones(d, issueByNumber);
        }
        if ("done".equals(status)) checkDonePrd(d, issueByNumber);
    }
    // Work decomposition is the milestone mapping in the herdr.meta/v1 shape:
    // a markdown table | Milestone | Issue | ... | whose Issue cell is #<id>.
    // Dependency truth stays in frontmatter blocked_by (already validated in
    // checkIssue); the new table carries no depends_on column. A live PRD with
    // a blank or missing Work decomposition is an error, never a silent skip.
    static void checkMilestones(Doc d, Map<Integer, Doc> issueByNumber) {
        String status = get(d, "status");
        boolean live = !"done".equals(status) && !"wontfix".equals(status);
        if (!hasSection(d.text, "Work decomposition")) {
            if (live) err(d, "live PRD missing required section ## Work decomposition");
            return;
        }
        String sec = sectionText(d.text, "Work decomposition");
        int rows = 0;
        boolean inTable = false;
        for (String line : sec.split("\\R")) {
            String t = line.trim();
            if (!t.startsWith("|")) {
                if (inTable) break;
                continue;
            }
            inTable = true;
            if (t.matches("\\|[-: |]+|")) continue;
            List<String> cells = mdRowCells(t);
            if (cells.size() < 2) {
                err(d, "malformed work-decomposition row: " + line);
                continue;
            }
            String cell = cells.get(1).trim();
            if (cells.get(0).trim().equalsIgnoreCase("Milestone") && cell.equalsIgnoreCase("Issue")) continue;
            if (cell.isBlank() || cell.startsWith("<")) continue;
            rows++;
            Integer n = null;
            Matcher m = Pattern.compile("#(\\d+)").matcher(cell);
            if (m.find()) n = parsePlainInt(m.group(1));
            if (n == null || !issueByNumber.containsKey(n))
                err(d, "work-decomposition row references missing issue " + cell);
        }
        if (rows == 0 && live) err(d, "live PRD has empty Work decomposition table");
    }

    static List<String> mdRowCells(String line) {
        List<String> out = new ArrayList<>();
        String t = line.trim();
        if (t.startsWith("|")) t = t.substring(1);
        if (t.endsWith("|")) t = t.substring(0, t.length() - 1);
        for (String part : t.split("\\|", -1)) out.add(part);
        return out;
    }

    static void checkDonePrd(Doc d, Map<Integer, Doc> issueByNumber) {
        String audit = sectionText(d.text, "Final audit");
        boolean hasTable = audit.contains("criterion,") || audit.lines().anyMatch(l -> l.trim().startsWith("|"));
        if (!hasSection(d.text, "Final audit") || !hasTable) err(d, "done PRD without Final audit table");
        if (!hasSection(d.text, "Command ablation")) err(d, "done PRD without Command ablation section");
        for (Doc is : issueByNumber.values()) {
            Integer iw = intVal(is, "wave");
            if (iw != null && iw.intValue() == d.number) {
                String st = get(is, "status");
                if (!List.of("done", "wontfix").contains(st)) err(d, "done PRD has open issue " + is.number + " (status " + st + ")");
            }
        }
    }
    static void checkIssue(Doc d, Map<Integer, Doc> prdByWave, Map<Integer, Doc> issueByNumber) {
        for (String k : List.of("schema", "issue", "title", "wave", "status", "assignee", "supervisor_gate", "blocked_by", "sessions"))
            if (!hasKey(d, k)) err(d, "missing frontmatter key " + k);
        if (!schemaOk(d)) err(d, "frontmatter schema must be " + schemaExpected(d));
        Integer n = intVal(d, "issue");
        if (n == null || n.intValue() != d.number) err(d, "frontmatter issue disagrees with path number " + d.number);
        Integer w = intVal(d, "wave");
        if (w == null) err(d, "frontmatter wave missing or malformed");
        String status = get(d, "status");
        if (status == null || !STATUS_ISSUE.contains(status)) err(d, "unknown status " + status);
        String closed = get(d, "closed");
        if (closed != null && !closed.isBlank() && !List.of("done", "wontfix").contains(status))
            err(d, "closed present while status is " + status);
        boolean open = List.of("proposed", "needs-info", "ready-for-agent", "ready-for-human", "in-progress").contains(status);
        if (open && !legacyClass(d)) {
            for (String sec : List.of("Objective", "Remaining work"))
                if (!hasSection(d.text, sec)) err(d, "open issue missing required section ## " + sec);
        }
        Doc prd = w == null ? null : prdByWave.get(w);
        if (w != null && w.intValue() != 0 && prd == null) err(d, "wave " + w + " has no PRD");
        if (prd != null && prd.archived != d.archived)
            err(d, "archive disagreement with PRD-" + w + " (issue archived=" + d.archived + ", prd archived=" + prd.archived + ")");
        for (String ref : listVal(d, "blocked_by")) {
            Integer m = parseRef(ref, "issue:");
            if (m == null) { err(d, "malformed blocked_by entry " + ref); continue; }
            if (m.intValue() == d.number) err(d, "blocked_by self-edge " + ref);
            else if (!issueByNumber.containsKey(m)) err(d, "blocked_by " + ref + " does not resolve");
        }
        if (prd != null && "in-progress".equals(status)) {
            for (String ref : listVal(prd, "blocked_by")) {
                Integer m = parseRef(ref, "prd:");
                Doc up = m == null ? null : prdByWave.get(m);
                if (up != null && !"done".equals(get(up, "status")))
                    err(d, "in-progress inside PRD-" + w + " blocked by non-done PRD-" + m);
            }
        }
    }
    static Integer parseRef(String ref, String prefix) {
        if (ref == null || !ref.startsWith(prefix)) return null;
        return parsePlainInt(ref.substring(prefix.length()));
    }
    static Integer parsePlainInt(String s) {
        try { return Integer.valueOf(s.trim()); } catch (Exception e) { return null; }
    }

    static void checkCycles(Map<Integer, Doc> byNumber, String prefix, String kind) {
        Map<Integer, Integer> state = new HashMap<>();
        for (Integer k : byNumber.keySet()) visitCycle(k, byNumber, prefix, kind, state);
    }
    static void visitCycle(Integer n, Map<Integer, Doc> byNumber, String prefix, String kind, Map<Integer, Integer> state) {
        Integer st = state.get(n);
        if (st != null && st.intValue() == 2) return;
        if (st != null && st.intValue() == 1) return;
        state.put(n, 1);
        Doc d = byNumber.get(n);
        if (d != null) {
            for (String ref : listVal(d, "blocked_by")) {
                Integer m = parseRef(ref, prefix);
                if (m == null || !byNumber.containsKey(m)) continue;
                Integer ms = state.get(m);
                if (ms != null && ms.intValue() == 1) {
                    err(d, kind + " dependency cycle via " + prefix + m);
                } else visitCycle(m, byNumber, prefix, kind, state);
            }
        }
        state.put(n, 2);
    }
    static String generateRoadmap(List<Doc> prds, List<Doc> issues) {
        Map<Integer, Doc> prdByWave = new TreeMap<>();
        for (Doc d : prds) prdByWave.putIfAbsent(d.number, d);
        Map<Integer, List<Doc>> byWave = new TreeMap<>();
        for (Doc d : issues) {
            Integer w = intVal(d, "wave");
            byWave.computeIfAbsent(w == null ? 0 : w, k -> new ArrayList<>()).add(d);
        }
        StringBuilder sb = new StringBuilder();
        sb.append("# Roadmap\n\n");
        sb.append("Generated by `scripts/tracker.java roadmap` from PRD and issue frontmatter. Do not hand-edit.\n\n");
        for (Doc p : prdByWave.values()) {
            sb.append("## Wave ").append(p.number).append(" \u2014 ").append(get(p, "title"))
              .append(" (").append(get(p, "status")).append(")");
            if (p.archived) sb.append(" (archived)");
            sb.append("\n\n");
            appendIssueTable(sb, byWave.getOrDefault(p.number, new ArrayList<>()));
        }
        sb.append("## Backlog (wave 0)\n\n");
        List<Doc> backlog = byWave.getOrDefault(0, new ArrayList<>());
        if (backlog.isEmpty()) sb.append("(none)\n\n"); else appendIssueTable(sb, backlog);
        sb.append("Generated-at: deterministic (no wall-clock timestamp)\n");
        return sb.toString();
    }

    static void appendIssueTable(StringBuilder sb, List<Doc> rows) {
        rows.sort(Comparator.comparingInt(d -> d.number));
        sb.append("| Issue | Title | Status | Blocked by |\n");
        sb.append("|---|---|---|---|\n");
        for (Doc d : rows) {
            String title = get(d, "title");
            if (title == null) title = "";
            sb.append("| ").append(d.number).append(" | ").append(title.replace("|", "\\|"))
              .append(" | ").append(get(d, "status")).append(" | ")
              .append(String.join(", ", listVal(d, "blocked_by"))).append(" |\n");
        }
        sb.append("\n");
    }
    static void checkRoadmapFresh(List<Doc> prds, List<Doc> issues) throws IOException {
        Path rm = docsDir.resolve("ROADMAP.md");
        if (!Files.isRegularFile(rm)) { err("docs/ROADMAP.md: missing (stale roadmap)"); return; }
        String want = generateRoadmap(prds, issues);
        String have = Files.readString(rm, StandardCharsets.UTF_8);
        if (!want.equals(have)) err("docs/ROADMAP.md: stale (regenerate with tracker.java roadmap)");
    }

    static int cmdRoadmap() throws IOException {
        List<Doc> prds = discoverPrds();
        List<Doc> issues = discoverIssues();
        Files.writeString(docsDir.resolve("ROADMAP.md"), generateRoadmap(prds, issues), StandardCharsets.UTF_8);
        System.out.println(displayPath(docsDir.resolve("ROADMAP.md")) + " written (" + prds.size() + " prds, " + issues.size() + " issues)");
        return 0;
    }

    static String displayPath(Path p) {
        try { return cwd.relativize(p).toString(); } catch (Exception e) { return p.toString(); }
    }
    static void checkParentGit() throws IOException {
        if (codeRoot == null) return;
        Path gitPath = codeRoot.resolve(".git");
        if (!Files.exists(gitPath)) return;
        String tracked = runGit(codeRoot, "ls-files", "--", "docs");
        if (tracked != null && !tracked.isBlank()) err("code repository tracks docs/ paths: " + tracked.lines().findFirst().orElse(""));
        Path gitDir = gitPath;
        if (Files.isRegularFile(gitPath)) {
            String content = Files.readString(gitPath, StandardCharsets.UTF_8).trim();
            if (content.startsWith("gitdir:")) gitDir = Path.of(content.substring(7).trim());
            if (!gitDir.isAbsolute()) gitDir = codeRoot.resolve(gitDir).normalize();
        }
        List<Path> candidates = new ArrayList<>();
        candidates.add(gitDir.resolve("info/exclude"));
        Path commonFile = gitDir.resolve("commondir");
        if (Files.isRegularFile(commonFile)) {
            String c = Files.readString(commonFile, StandardCharsets.UTF_8).trim();
            Path common = Path.of(c);
            if (!common.isAbsolute()) common = gitDir.resolve(common).normalize();
            candidates.add(common.resolve("info/exclude"));
        }
        boolean ok = false;
        for (Path ex : candidates) {
            if (!Files.isRegularFile(ex)) continue;
            for (String line : Files.readString(ex, StandardCharsets.UTF_8).split("\\R")) {
                String t = line.trim();
                if (t.equals("/docs") || t.equals("docs")) { ok = true; break; }
            }
            if (ok) break;
        }
        if (!ok) err("code repository .git/info/exclude missing root-anchored /docs exclusion");
    }

    static String runGit(Path dir, String... args) {
        try {
            List<String> cmd = new ArrayList<>();
            cmd.add("git"); cmd.add("-C"); cmd.add(dir.toString());
            cmd.addAll(List.of(args));
            Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
            String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            int rc = p.waitFor();
            return rc == 0 ? out : null;
        } catch (Exception e) { return null; }
    }
    static int cmdNext(String[] args) throws IOException, Fail {
        if (args.length != 3) { System.err.println("usage: tracker.java next <slug> <wave>"); return 2; }
        String slug = slugify(args[1]);
        Integer wave = parsePlainInt(args[2]);
        if (slug.isEmpty() || wave == null || wave.intValue() < 0) { System.err.println("tracker FAIL: invalid slug or wave"); return 2; }
        List<Doc> issues = discoverIssues();
        int max = 0;
        for (Doc d : issues) {
            max = Math.max(max, d.number);
            String existing = d.folderForm ? d.file.getParent().getFileName().toString() : d.file.getFileName().toString();
            existing = existing.replaceFirst("^\\d+-", "").replaceAll("\\.md$", "");
            if (existing.equals(slug)) throw new Fail("slug already exists: " + displayPath(d.file));
        }
        int next = max + 1;
        if (wave.intValue() != 0) {
            boolean prdExists = false;
            for (Doc d : discoverPrds()) if (d.number == wave.intValue()) prdExists = true;
            if (!prdExists) throw new Fail("wave " + wave + " has no PRD; refusing stub that cannot pass check");
        }
        String num = String.format(Locale.ROOT, "%03d", next);
        Path target = docsDir.resolve("issues").resolve(num + "-" + slug + ".md");
        if (Files.exists(target)) throw new Fail("slug already exists for number " + num + ": " + displayPath(target));
        Path template = docsDir.resolve("issues/TEMPLATE.md");
        if (!Files.isRegularFile(template)) throw new Fail("issues/TEMPLATE.md missing");
        String title = humanTitle(slug);
        String stub = Files.readString(template, StandardCharsets.UTF_8)
            .replace("issue: <NNN>", "issue: " + num)
            .replace("title: \"<short imperative title>\"", "title: \"" + title + "\"")
            .replace("wave: <N>", "wave: " + wave)
            .replace("# <Title>", "# " + title);
        Files.writeString(target, stub, StandardCharsets.UTF_8, java.nio.file.StandardOpenOption.CREATE_NEW);
        Files.writeString(docsDir.resolve("ROADMAP.md"), generateRoadmap(discoverPrds(), discoverIssues()), StandardCharsets.UTF_8);
        System.out.println(displayPath(target));
        return 0;
    }

    static String slugify(String s) {
        return s.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", "-").replaceAll("^-+|-+$", "").replaceAll("-{2,}", "-");
    }
    static String humanTitle(String slug) {
        if (slug.isEmpty()) return slug;
        String t = slug.replace('-', ' ');
        return Character.toUpperCase(t.charAt(0)) + t.substring(1);
    }
}