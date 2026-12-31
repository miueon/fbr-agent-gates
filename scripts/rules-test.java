import java.io.IOException;
import java.io.InputStream;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.TimeUnit;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

// Rule regression harness (issue 007). One command, five suites:
//   attribution-probe 043 permanent counterexample for rule-attribution validation
//   ast-grep    rules/test declarations + snapshots, completeness over rules/sg_rules
//   java-lint   engine/fixtures/java-lint batch against rules-test-expectations.csv
//   error-prone engine/fixtures/error-prone batch against the same expectations file
//   rule-ledger every corpus id live exactly once per engine; retired rows have no corpus
// The two engine suites run in a synthetic Gradle root staged under a temp dir:
// settings.gradle.kts + build.gradle.kts satisfy RepoMetadata, fixtures are copied
// to tools/fixtures/<engine>/ (the upstream layout the engines special-case),
// and error-prone additionally gets minimal core.framework stub sources under the
// synthetic module source root so symbol resolution needs no application repo.
class RulesTest {

  // Every active ast-grep rule runs live: the suite executes the full corpus
  // unfiltered and fails on any missed invalid case, empty snapshot, or count
  // mismatch. No rule is classified as expected-dead.

  // Catalog ids with no positive fixture anywhere (no upstream fixture exists).
  // Empty since 043: every catalog id owns an executing packaged witness.
  static final Set<String> JL_UNCOVERED = new TreeSet<>(List.of());
  static final Set<String> EP_UNCOVERED = new TreeSet<>(List.of());

  record Proc(int exit, String stdout, String stderr) {}

  record Expectation(String engine, String file, String kind, String rule, List<Integer> lines, String note) {}

  record Diagnostic(String file, int line, String rule, String severity) {}

  static final class Suite {
    final String name;
    String okLine;
    final List<String> failures = new ArrayList<>();
    Suite(String name) { this.name = name; }
    void fail(String message) { failures.add(message); }
  }

  static int procCounter;
  static Path scratchDir;
  static Path candidateJar;
  static String candidateJarSha256;

  // Candidate mode (issue 040): --candidate-jar and --candidate-jar-sha256 must
  // be given together. The oracle then runs against that exact jar, verified by
  // digest; newest-mtime selection and source-freshness are never consulted.
  // There is deliberately no flag or env that skips verification.
  static boolean parseCandidateArgs(String[] args) {
    for (int i = 0; i < args.length; i++) {
      if (args[i].equals("--candidate-jar") && i + 1 < args.length) {
        candidateJar = Path.of(args[++i]).toAbsolutePath().normalize();
      } else if (args[i].equals("--candidate-jar-sha256") && i + 1 < args.length) {
        candidateJarSha256 = args[++i];
      } else {
        System.out.println("rules-test: FAIL unknown or incomplete argument '" + args[i]
            + "'; supported: --candidate-jar <path> --candidate-jar-sha256 <hex>");
        return false;
      }
    }
    if ((candidateJar == null) != (candidateJarSha256 == null)) {
      System.out.println("rules-test: FAIL --candidate-jar and --candidate-jar-sha256 must be given together");
      return false;
    }
    return true;
  }

  public static void main(String[] args) {
    int exit;
    try {
      exit = parseCandidateArgs(args) ? run() : 1;
    } catch (Exception e) {
      System.out.println("rules-test: FAIL " + e.getClass().getSimpleName() + ": " + sanitize(String.valueOf(e.getMessage()), null));
      exit = 1;
    }
    System.exit(exit);
  }
  static int run() throws Exception {
    Path root = Path.of("").toAbsolutePath().normalize();
    if (!Files.isRegularFile(root.resolve("rules/sgconfig.yml"))) {
      System.out.println("rules-test: FAIL run from the repository root (rules/sgconfig.yml not found)");
      return 1;
    }
    scratchDir = Files.createTempDirectory("gates-rules-test-");
    List<Suite> suites = new ArrayList<>();
    try {
      suites.add(attributionProbeSuite(root));
      suites.add(astGrepSuite(root));
      suites.add(javaLintSuite(root));
      suites.add(errorProneSuite(root));
      suites.add(ledgerSuite(root));
    } finally {
      deleteRecursively(scratchDir);
    }
    boolean failed = false;
    for (Suite suite : suites) {
      if (suite.failures.isEmpty()) {
        System.out.println(suite.okLine);
      } else {
        failed = true;
        System.out.println(suite.name + ": FAIL");
        suite.failures.stream().distinct().sorted().forEach(f -> System.out.println("  " + sanitize(f, scratchDir)));
      }
    }
    return failed ? 1 : 0;
  }

  static Suite astGrepSuite(Path root) throws Exception {
    Suite suite = new Suite("ast-grep");
    List<String> activeIds = activeAstGrepIds(root, suite);
    Map<String, int[]> declared = declaredAstGrepCases(root, suite);
    for (String id : activeIds) {
      if (!declared.containsKey(id)) suite.fail("active rule " + id + " has no test declaration in rules/test");
    }
    for (String id : declared.keySet()) {
      if (!activeIds.contains(id)) suite.fail("test declaration references unknown or retired rule " + id);
    }
    int cases = declared.values().stream().mapToInt(c -> c[0] + c[1]).sum();
    String version = run(List.of("ast-grep", "--version"), root, 30).stdout().strip();
    if (!version.contains("0.45.3")) {
      suite.fail("ast-grep version is '" + version + "', expected pinned 0.45.3");
    }
    if (suite.failures.isEmpty()) {
      Proc live = run(List.of("ast-grep", "test", "-c", "rules/sgconfig.yml", "--color=never"), root, 300);
      Matcher passed = Pattern.compile("(\\d+) passed").matcher(live.stdout());
      boolean found = passed.find();
      boolean countOk = found && Integer.parseInt(passed.group(1)) == activeIds.size();
      if (live.exit() != 0 || !countOk) {
        suite.fail("ast-grep test run failed (exit " + live.exit() + ", executed "
            + (found ? passed.group(1) : "?") + " of " + activeIds.size() + " rules)");
        live.stdout().lines().filter(l -> l.contains("FAIL") || l.startsWith("["))
            .forEach(l -> suite.fail("ast-grep: " + l.strip()));
      }
    }
    if (suite.failures.isEmpty()) {
      suite.okLine = "ast-grep: " + activeIds.size() + " rules, " + cases + " cases, ok";
    }
    return suite;
  }
  static List<String> activeAstGrepIds(Path root, Suite suite) throws IOException {
    List<String> ids = new ArrayList<>();
    try (Stream<Path> stream = Files.list(root.resolve("rules/sg_rules"))) {
      for (Path file : stream.filter(p -> p.getFileName().toString().endsWith(".sg.yaml")).sorted().toList()) {
        String stem = file.getFileName().toString().replaceAll("\\.sg\\.yaml$", "");
        String id = null;
        for (String line : Files.readString(file).split("\\n")) {
          Matcher m = Pattern.compile("^id:\\s*(\\S+)\\s*$").matcher(line);
          if (m.find()) { id = m.group(1); break; }
        }
        if (id == null) {
          suite.fail("rule file " + file.getFileName() + " has no id");
        } else if (!id.equals(stem)) {
          suite.fail("rule file " + file.getFileName() + " declares id " + id);
        } else {
          ids.add(id);
        }
      }
    }
    ids.sort(null);
    if (ids.isEmpty()) suite.fail("no active ast-grep rules found under rules/sg_rules");
    return ids;
  }

  static Map<String, int[]> declaredAstGrepCases(Path root, Suite suite) throws IOException {
    Map<String, int[]> declared = new TreeMap<>();
    Path testDir = root.resolve("rules/test");
    if (!Files.isDirectory(testDir)) {
      suite.fail("rules/test directory is missing");
      return declared;
    }
    try (Stream<Path> stream = Files.list(testDir)) {
      for (Path file : stream.filter(p -> p.getFileName().toString().endsWith(".yml")).sorted().toList()) {
        String id = null;
        int valid = 0;
        int invalid = 0;
        String section = null;
        for (String line : Files.readString(file).split("\\n")) {
          Matcher m = Pattern.compile("^id:\\s*(\\S+)\\s*$").matcher(line);
          if (m.find()) id = m.group(1);
          if (line.equals("valid:")) section = "valid";
          else if (line.equals("invalid:")) section = "invalid";
          else if (line.startsWith("  -")) {
            if ("valid".equals(section)) valid++;
            else if ("invalid".equals(section)) invalid++;
          }
        }
        if (id == null) {
          suite.fail("test file " + file.getFileName() + " has no id");
          continue;
        }
        if (valid == 0) suite.fail("rule " + id + " has no valid case in " + file.getFileName());
        if (invalid == 0) suite.fail("rule " + id + " has no invalid case in " + file.getFileName());
        declared.merge(id, new int[] {valid, invalid}, (a, b) -> new int[] {a[0] + b[0], a[1] + b[1]});
      }
    }
    return declared;
  }
  static Suite javaLintSuite(Path root) throws Exception {
    Suite suite = new Suite("java-lint");
    List<String> catalog = javaLintCatalogIds(root);
    List<Expectation> expectations = expectations("java-lint", root, suite);
    Map<String, Set<String>> ledgerSeverity = ledgerSeverity(root, suite);
    Path stage = stageFixtureRoot(root, "java-lint", "java-lint");
    List<String> files = fixtureFiles(stage, "java-lint");
    List<Diagnostic> actual = new ArrayList<>();
    Path jar = packagedJar(root, suite);
    if (jar == null) return suite;
    List<String> args = new ArrayList<>(files);
    Proc proc = runJavaLint(jar, args, stage, 900);
    Pattern finding = Pattern.compile("^tools/fixtures/java-lint/([^:]+):(\\d+): (\\S+) \\(([a-z]+), java-lint\\) (.*)$");
    parseDiagnostics("java-lint", proc, finding, catalog, ledgerSeverity, files.size(), actual, suite);
    int cases = compareExpectations("java-lint", expectations, catalog, JL_UNCOVERED, actual, root, suite);
    if (suite.failures.isEmpty()) {
      suite.okLine = "java-lint: " + catalog.size() + " rules, " + files.size() + " files, " + cases
          + " cases, ok (uncovered: " + String.join(", ", JL_UNCOVERED) + ")";
    }
    return suite;
  }

  static Suite errorProneSuite(Path root) throws Exception {
    Suite suite = new Suite("error-prone");
    List<String> catalog = catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/errorprone/ErrorProneLocal.scala"),
        Pattern.compile("displayId = \"([^\"]+)\""));
    List<Expectation> expectations = expectations("error-prone", root, suite);
    Map<String, Set<String>> ledgerSeverity = ledgerSeverity(root, suite);
    Path stage = stageFixtureRoot(root, "error-prone", "error-prone");
    stageStubs(stage);
    List<String> files = fixtureFiles(stage, "error-prone");
    List<Diagnostic> actual = new ArrayList<>();
    Path jar = packagedJar(root, suite);
    if (jar == null) return suite;
    List<String> args = new ArrayList<>(List.of("--module", ":backend:fixtures"));
    args.addAll(files);
    Proc proc = runErrorProne(jar, args, stage, 900);
    Pattern finding = Pattern.compile("^tools/fixtures/error-prone/(.+):(\\d+): (\\S+) \\(([a-z]+), error-prone\\) (.*)$");
    parseDiagnostics("error-prone", proc, finding, catalog, ledgerSeverity, files.size(), actual, suite);
    int cases = compareExpectations("error-prone", expectations, catalog, EP_UNCOVERED, actual, root, suite);
    if (suite.failures.isEmpty()) {
      suite.okLine = "error-prone: " + catalog.size() + " checks, " + files.size() + " files, " + cases
          + " cases, ok (uncovered: " + String.join(", ", EP_UNCOVERED) + ")";
    }
    return suite;
  }
  // Ledger completeness (issue 008): every id in every corpus appears exactly once as
  // live in its engine, retired rows have no corpus entry, and ledger rows are
  // well-formed. Uniqueness is per engine: an id may be live in two engines (e.g.
  // no-boolean-flag-state in ast-grep and error-prone); the ledger decides ownership
  // per (id, engine), which is what the four issue-008 retirements changed.
  static Suite ledgerSuite(Path root) throws Exception {
    Suite suite = new Suite("rule-ledger");
    Path ledger = root.resolve("rules/rule-ledger.csv");
    if (!Files.isRegularFile(ledger)) {
      suite.fail("rules/rule-ledger.csv is missing");
      return suite;
    }
    List<String> lines = Files.readString(ledger).lines().toList();
    if (lines.isEmpty() || !lines.get(0).equals("rule_id,engine,severity,status,owner_issue,notes")) {
      suite.fail("rule-ledger: header mismatch in rules/rule-ledger.csv");
      return suite;
    }
    Map<String, Set<String>> corpusByEngine = Map.of(
        "ast-grep", new TreeSet<>(activeAstGrepIds(root, suite)),
        "java-lint", new TreeSet<>(javaLintCatalogIds(root)),
        "error-prone", new TreeSet<>(catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/errorprone/ErrorProneLocal.scala"),
            Pattern.compile("displayId = \"([^\"]+)\""))));
    Map<String, Map<String, Integer>> liveCounts = new TreeMap<>();
    Map<String, Set<String>> retiredByEngine = new TreeMap<>();
    int liveRows = 0;
    int retiredRows = 0;
    for (int i = 1; i < lines.size(); i++) {
      String line = lines.get(i);
      if (line.isBlank()) continue;
      String[] f = line.split(",", 6);
      if (f.length != 6) {
        suite.fail("rule-ledger: malformed row " + (i + 1) + " in rules/rule-ledger.csv");
        continue;
      }
      String id = f[0];
      String engine = f[1];
      String status = f[3];
      if (!corpusByEngine.containsKey(engine)) {
        suite.fail("rule-ledger: row " + (i + 1) + " names unknown engine " + engine);
        continue;
      }
      if (!status.equals("live") && !status.equals("retired")) {
        suite.fail("rule-ledger: rule " + id + " has unknown status " + status);
        continue;
      }
      if (!f[4].matches("issue:\\d+|java-coreng")) {
        suite.fail("rule-ledger: rule " + id + " has owner_issue " + f[4] + ", expected issue:NNN or java-coreng");
      }
      if (status.equals("live")) {
        liveRows++;
        liveCounts.computeIfAbsent(engine, k -> new TreeMap<>()).merge(id, 1, Integer::sum);
      } else {
        retiredRows++;
        retiredByEngine.computeIfAbsent(engine, k -> new TreeSet<>()).add(id);
      }
    }
    for (Map.Entry<String, Set<String>> corpus : corpusByEngine.entrySet()) {
      String engine = corpus.getKey();
      Map<String, Integer> liveIds = liveCounts.getOrDefault(engine, Map.of());
      for (String id : corpus.getValue()) {
        int n = liveIds.getOrDefault(id, 0);
        if (n == 0) suite.fail("rule-ledger: " + engine + " rule " + id + " is missing from the ledger or not live");
        else if (n > 1) suite.fail("rule-ledger: " + engine + " rule " + id + " appears " + n + " times as live");
      }
      for (String id : liveIds.keySet()) {
        if (!corpus.getValue().contains(id)) {
          suite.fail("rule-ledger: live ledger row names " + engine + " rule " + id + " absent from the corpus");
        }
      }
      for (String id : retiredByEngine.getOrDefault(engine, Set.of())) {
        if (corpus.getValue().contains(id)) {
          suite.fail("rule-ledger: retired " + engine + " rule " + id + " still has a corpus entry");
        }
      }
    }
    if (suite.failures.isEmpty()) {
      suite.okLine = "rule-ledger: " + (liveRows + retiredRows) + " rows, " + liveRows + " live, " + retiredRows
          + " retired, ok (ast-grep " + corpusByEngine.get("ast-grep").size() + " live, java-lint "
          + corpusByEngine.get("java-lint").size() + ", error-prone " + corpusByEngine.get("error-prone").size() + ")";
    }
    return suite;
  }

  static List<String> javaLintCatalogIds(Path root) throws IOException {
    List<String> ids = new ArrayList<>(catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/linter/JavaLint.scala"),
        Pattern.compile("(?m)^\\s+id = \"([^\"]+)\"")));
    ids.addAll(catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/linter/CoreContractRules.scala"),
        Pattern.compile("(?m)rule\\(\"([^\"]+)\"")));
    return ids;
  }

  static List<String> catalogIds(Path source, Pattern pattern) throws IOException {
    List<String> ids = new ArrayList<>();
    Matcher m = pattern.matcher(Files.readString(source));
    while (m.find()) ids.add(m.group(1));
    return ids;
  }

  static List<Expectation> expectations(String engine, Path root, Suite suite) throws IOException {
    List<Expectation> rows = new ArrayList<>();
    for (Expectation row : readExpectationRows(root.resolve("engine/fixtures/rules-test-expectations.csv"), suite)) {
      if (row.engine().equals(engine)) rows.add(row);
    }
    return rows;
  }

  static List<Expectation> readExpectationRows(Path file, Suite suite) throws IOException {
    List<Expectation> rows = new ArrayList<>();
    List<String> lines = Files.readString(file).lines().toList();
    if (lines.isEmpty() || !lines.get(0).equals("engine,file,kind,rule,lines,note")) {
      suite.fail("expectations header mismatch in " + file.getFileName());
      return rows;
    }
    for (int i = 1; i < lines.size(); i++) {
      String line = lines.get(i);
      if (line.isBlank()) continue;
      String[] f = line.split(",", -1);
      if (f.length != 6) {
        suite.fail("malformed expectations row " + (i + 1) + " in " + file.getFileName());
        continue;
      }
      List<Integer> expected = new ArrayList<>();
      if (!f[4].equals("-")) {
        for (String n : f[4].split(";")) expected.add(Integer.parseInt(n));
      }
      rows.add(new Expectation(f[0], f[1], f[2], f[3], expected, f[5]));
    }
    return rows;
  }

  static Map<String, Set<String>> ledgerSeverity(Path root, Suite suite) throws IOException {
    Map<String, Set<String>> severity = new TreeMap<>();
    List<String> lines = Files.readString(root.resolve("rules/rule-ledger.csv")).lines().toList();
    for (int i = 1; i < lines.size(); i++) {
      String line = lines.get(i);
      if (line.isBlank()) continue;
      String[] f = line.split(",", 6);
      if (f.length != 6 || !f[3].equals("live")) continue;
      Set<String> allowed = Set.of(f[2].split("\\|"));
      Set<String> prev = severity.putIfAbsent(f[1] + "|" + f[0], allowed);
      if (prev != null && !prev.equals(allowed)) {
        suite.fail("rule-ledger: conflicting severities for " + f[1] + " rule " + f[0]);
      }
    }
    return severity;
  }

  static void parseDiagnostics(String engine, Proc proc, Pattern finding, List<String> catalog,
      Map<String, Set<String>> ledgerSeverity, int fixtureCount, List<Diagnostic> actual, Suite suite) {
    String stdout = proc.stdout();
    List<String> outLines = stdout.isEmpty() ? List.of() : List.of(stdout.split("\\n", -1));
    int unparsed = 0;
    List<String> samples = new ArrayList<>();
    for (String line : outLines) {
      if (line.isBlank()) continue;
      Matcher m = finding.matcher(line);
      if (m.find()) {
        String rule = m.group(3);
        String severity = m.group(4);
        int lineNo = Integer.parseInt(m.group(2));
        if (!catalog.contains(rule)) {
          suite.fail(engine + ": unmapped diagnostic rule " + rule + " in " + m.group(1) + ":" + m.group(2));
          continue;
        }
        Set<String> ledger = ledgerSeverity.get(engine + "|" + rule);
        if (ledger == null) {
          suite.fail(engine + ": diagnostic rule " + rule + " has no live ledger severity");
        } else if (!ledger.contains(severity)) {
          suite.fail(engine + ": severity mismatch for " + rule + " in " + m.group(1) + ":" + m.group(2)
              + " expected one of " + ledger + " but found " + severity);
        }
        actual.add(new Diagnostic(m.group(1), lineNo, rule, severity));
      } else {
        unparsed++;
        if (samples.size() < 3) samples.add(line.strip());
      }
    }
    if (unparsed > 0) {
      suite.fail(engine + ": parser completeness: " + unparsed + " unparsed stdout line(s), first: " + samples);
    }
    if (!stdout.isEmpty() && !stdout.endsWith("\n")) {
      suite.fail(engine + ": parser completeness: stdout does not end with newline (possible truncation)");
    }
    boolean hasError = actual.stream().anyMatch(d -> d.severity().equals("error"));
    int expectedExit = hasError ? 1 : 0;
    if (proc.exit() != expectedExit) {
      suite.fail(engine + ": exit-semantics mismatch: exit " + proc.exit() + " with "
          + actual.size() + " diagnostic(s), " + (hasError ? "error present" : "no error")
          + "; expected exit " + expectedExit);
    }
    if (fixtureCount == 0) {
      suite.fail(engine + ": zero execution: no fixture files staged");
    }
    for (String line : proc.stderr().split("\\n")) {
      if (line.startsWith("error:")) suite.fail(engine + " engine error: " + line);
    }
  }

  // Attribution law (issue 043 ruling ②): every expectation row, of every kind in
  // either engine, must name a rule from the same-engine catalog. Empty and "-"
  // rules are rejected outright: a rule-less row is skipped by found-vs-expected
  // matching, so it can neither be satisfied nor refuted by engine output.
  static boolean attributionValid(Expectation row, List<String> catalog) {
    return !row.rule().isEmpty() && !row.rule().equals("-") && catalog.contains(row.rule());
  }

  // Permanent counterexample (issue 043 ruling ③): the committed probe rows under
  // engine/fixtures/probe-attribution/ are driven through the same
  // compareExpectations validation the engine suites use, on synthetic roots.
  // The unowned probe row must be rejected and the valid control must pass;
  // removing or weakening attribution validation therefore fails this suite on
  // every run, naming the probe fixture. Probe fixtures live outside the staged
  // fixture roots, so clean runs never scan them.
  static Suite attributionProbeSuite(Path root) throws Exception {
    Suite suite = new Suite("attribution-probe");
    Path probeDir = root.resolve("engine/fixtures/probe-attribution");
    List<Expectation> rows = readExpectationRows(probeDir.resolve("attribution-probe-expectations.csv"), suite);
    List<String> catalog = javaLintCatalogIds(root);
    Expectation probe = null;
    Expectation control = null;
    for (Expectation row : rows) {
      if (row.file().equals("AttributionProbeUnownedNegative.java")) {
        if (probe != null) suite.fail("attribution-probe: duplicate probe row for " + row.file());
        probe = row;
      } else if (row.file().equals("AttributionControlNegative.java")) {
        if (control != null) suite.fail("attribution-probe: duplicate control row for " + row.file());
        control = row;
      } else {
        suite.fail("attribution-probe: unclassified probe row for " + row.file()
            + " (rule '" + row.rule() + "', kind " + row.kind() + ")");
      }
    }
    if (probe == null) {
      suite.fail("attribution-probe: missing probe row for AttributionProbeUnownedNegative.java in attribution-probe-expectations.csv");
    }
    if (control == null) {
      suite.fail("attribution-probe: missing control row for AttributionControlNegative.java in attribution-probe-expectations.csv");
    }
    if (probe != null) checkAttributionOutcome(probeDir, probe, catalog, suite, true);
    if (control != null) checkAttributionOutcome(probeDir, control, catalog, suite, false);
    if (suite.failures.isEmpty()) {
      suite.okLine = "attribution-probe: unowned probe rejected, valid control accepted, ok";
    }
    return suite;
  }

  static void checkAttributionOutcome(Path probeDir, Expectation row, List<String> catalog, Suite suite, boolean expectRejection) throws Exception {
    String label = expectRejection ? "probe" : "control";
    Path source = probeDir.resolve(row.file());
    if (!Files.isRegularFile(source)) {
      suite.fail("attribution-probe: missing committed probe fixture " + row.file());
      return;
    }
    Path synthRoot = scratchDir.resolve("attribution-" + label + "-root");
    Path fixtureDir = synthRoot.resolve("engine/fixtures/java-lint");
    Files.createDirectories(fixtureDir);
    Files.copy(source, fixtureDir.resolve(row.file()));
    Set<String> uncoveredAllowed = new TreeSet<>(catalog);
    if ((row.kind().equals("positive") || row.kind().equals("support")) && !row.lines().isEmpty()) {
      uncoveredAllowed.remove(row.rule());
    }
    Suite inner = new Suite("attribution-synthetic");
    compareExpectations("java-lint", List.of(row), catalog, uncoveredAllowed, List.of(), synthRoot, inner);
    if (expectRejection) {
      boolean rejected = inner.failures.stream().anyMatch(f -> f.contains(row.file()) && f.contains("unattributed"));
      if (!rejected) {
        suite.fail("attribution-probe: probe fixture " + row.file() + " row (rule '" + row.rule()
            + "', kind " + row.kind() + ") was not rejected by attribution validation; validation removed or weakened");
      }
    } else if (!inner.failures.isEmpty()) {
      suite.fail("attribution-probe: control fixture " + row.file() + " row (rule '" + row.rule()
          + "', kind " + row.kind() + ") was rejected by attribution validation: " + String.join(" | ", inner.failures));
    }
  }

  static int compareExpectations(String engine, List<Expectation> rows, List<String> catalog,
      Set<String> uncoveredAllowed, List<Diagnostic> actual,
      Path root, Suite suite) throws IOException {
    Path fixtureRoot = root.resolve("engine/fixtures/" + engine);
    Set<String> classified = new TreeSet<>();
    Map<String, Expectation> byKey = new LinkedHashMap<>();
    for (Expectation row : rows) {
      classified.add(row.file());
      String key = row.file() + "|" + row.rule();
      Expectation prev = byKey.get(key);
      if (prev != null) {
        suite.fail(engine + ": duplicate expectation for " + row.file() + " rule " + row.rule());
      }
      byKey.putIfAbsent(key, row);
      if (!Files.isRegularFile(fixtureRoot.resolve(row.file()))) {
        suite.fail(engine + ": expectation names missing fixture " + row.file());
      }
      if (!attributionValid(row, catalog)) {
        suite.fail(engine + ": expectation for " + row.file() + " has unattributed rule '"
            + (row.rule().isEmpty() ? "<empty>" : row.rule()) + "' (kind " + row.kind()
            + "); every " + engine + " row must name a rule in the " + engine + " catalog");
      }
      if (row.kind().equals("positive") && row.lines().isEmpty()) {
        suite.fail(engine + ": positive expectation without lines for " + row.file() + " rule " + row.rule());
      }
      if (row.kind().equals("negative") && !row.lines().isEmpty()) {
        suite.fail(engine + ": negative expectation with lines for " + row.file() + " rule " + row.rule());
      }
      if (row.kind().equals("collateral") && row.note().isBlank()) {
        suite.fail(engine + ": collateral expectation without adjudication note for " + row.file() + " rule " + row.rule());
      }
      if (row.kind().equals("collateral") && row.lines().isEmpty()) {
        suite.fail(engine + ": collateral expectation without lines for " + row.file() + " rule " + row.rule());
      }
      switch (row.kind()) {
        case "positive", "negative", "support", "defect", "collateral" -> {}
        default -> suite.fail(engine + ": unknown kind " + row.kind() + " for " + row.file());
      }
    }
    try (Stream<Path> stream = Files.walk(fixtureRoot)) {
      for (Path p : stream.filter(p -> p.getFileName().toString().endsWith(".java")).sorted().toList()) {
        String rel = fixtureRoot.relativize(p).toString().replace('\\', '/');
        if (!classified.contains(rel)) suite.fail(engine + ": fixture " + rel + " has no expectation row");
      }
    }
    Map<String, List<Integer>> actualByKey = new TreeMap<>();
    for (Diagnostic d : actual) {
      actualByKey.computeIfAbsent(d.file() + "|" + d.rule(), k -> new ArrayList<>()).add(d.line());
    }
    for (List<Integer> found : actualByKey.values()) found.sort(null);
    for (Expectation row : byKey.values()) {
      if (row.rule().equals("-")) continue;
      List<Integer> found = new ArrayList<>(actualByKey.getOrDefault(row.file() + "|" + row.rule(), List.of()));
      List<Integer> expected = new ArrayList<>(row.lines());
      expected.sort(null);
      if (!found.equals(expected)) {
        suite.fail(engine + ": " + row.file() + ": rule " + row.rule() + " expected lines "
            + expected + " but found " + found);
      }
    }
    for (Map.Entry<String, List<Integer>> entry : actualByKey.entrySet()) {
      String key = entry.getKey();
      int sep = key.lastIndexOf('|');
      String file = key.substring(0, sep);
      String rule = key.substring(sep + 1);
      Expectation row = byKey.get(key);
      if (row == null) {
        suite.fail(engine + ": unexpected diagnostic (no expectation) " + file + " rule " + rule
            + " lines " + entry.getValue());
      } else if (row.kind().equals("negative") && !entry.getValue().isEmpty()) {
        suite.fail(engine + ": negative fixture " + file + " rule " + rule + " fired at " + entry.getValue()
            + " but expectation declares silence");
      }
    }
    Set<String> covered = new TreeSet<>();
    for (Expectation row : rows) {
      if ((row.kind().equals("positive") || row.kind().equals("support")) && !row.lines().isEmpty()) {
        covered.add(row.rule());
      }
    }
    Set<String> uncovered = new TreeSet<>(catalog);
    uncovered.removeAll(covered);
    if (!uncovered.equals(uncoveredAllowed)) {
      suite.fail(engine + ": uncovered rules " + uncovered + " differ from classified allowlist " + uncoveredAllowed);
    }
    return byKey.size();
  }
  static Path stageFixtureRoot(Path root, String label, String engine) throws IOException {
    Path stage = scratchDir.resolve(label + "-root");
    Files.createDirectories(stage);
    Files.writeString(stage.resolve("settings.gradle.kts"),
        "rootProject.name = \"gates-fixture-root\"\ninclude(\"backend:fixtures\")\n");
    Files.writeString(stage.resolve("build.gradle.kts"), "// synthetic fixture root staged by rules-test\n");
    Path fixtures = root.resolve("engine/fixtures/" + engine);
    Path target = stage.resolve("tools/fixtures/" + engine);
    try (Stream<Path> stream = Files.walk(fixtures)) {
      for (Path p : stream.filter(Files::isRegularFile).sorted().toList()) {
        Path dest = target.resolve(fixtures.relativize(p));
        Files.createDirectories(dest.getParent());
        Files.copy(p, dest, StandardCopyOption.REPLACE_EXISTING);
      }
    }
    return stage;
  }

  static List<String> fixtureFiles(Path stage, String engine) throws IOException {
    Path base = stage.resolve("tools/fixtures/" + engine);
    if (!Files.isDirectory(base)) return List.of();
    try (Stream<Path> stream = Files.walk(base)) {
      return stream.filter(p -> p.getFileName().toString().endsWith(".java"))
          .sorted()
          .map(p -> stage.relativize(p).toString().replace('\\', '/'))
          .toList();
    }
  }

  static void stageStubs(Path stage) throws IOException {
    Path base = stage.resolve("backend/fixtures/src/main/java");
    Map<String, String> stubs = new LinkedHashMap<>();
    stubs.put("core/framework/api/http/HTTPStatus.java",
        "package core.framework.api.http;\npublic enum HTTPStatus { OK, BAD_REQUEST, NOT_FOUND, CONFLICT, BAD_GATEWAY, INTERNAL_SERVER_ERROR }\n");
    stubs.put("core/framework/api/validate/NotNull.java",
        "package core.framework.api.validate;\nimport java.lang.annotation.*;\n@Target({ElementType.FIELD, ElementType.METHOD, ElementType.PARAMETER})\n@Retention(RetentionPolicy.RUNTIME)\npublic @interface NotNull {}\n");
    stubs.put("core/framework/api/web/service/GET.java", annotationStub("GET", "ElementType.METHOD", ""));
    stubs.put("core/framework/api/web/service/POST.java", annotationStub("POST", "ElementType.METHOD", ""));
    stubs.put("core/framework/api/web/service/Path.java", annotationStub("Path", "{ElementType.METHOD, ElementType.TYPE}", "String value();"));
    stubs.put("core/framework/api/web/service/PathParam.java", annotationStub("PathParam", "ElementType.PARAMETER", "String value();"));
    stubs.put("core/framework/api/web/service/ResponseStatus.java",
        "package core.framework.api.web.service;\nimport core.framework.api.http.HTTPStatus;\nimport java.lang.annotation.*;\n@Target(ElementType.TYPE)\n@Retention(RetentionPolicy.RUNTIME)\npublic @interface ResponseStatus { HTTPStatus value(); }\n");
    stubs.put("core/framework/log/ErrorCode.java",
        "package core.framework.log;\npublic interface ErrorCode { String errorCode(); }\n");
    stubs.put("core/framework/kafka/MessagePublisher.java",
        "package core.framework.kafka;\npublic interface MessagePublisher<T> { void publish(T message); }\n");
    stubs.put("core/framework/db/Repository.java",
        "package core.framework.db;\npublic interface Repository<T> { void insert(T entity); void insertIgnore(T entity); void upsert(T entity); void update(T entity); void partialUpdate(T entity); }\n");
    stubs.put("core/framework/mongo/MongoCollection.java",
        "package core.framework.mongo;\npublic interface MongoCollection<T> { void insert(T entity); void replace(T entity); }\n");
    for (Map.Entry<String, String> stub : stubs.entrySet()) {
      Path dest = base.resolve(stub.getKey());
      Files.createDirectories(dest.getParent());
      Files.writeString(dest, stub.getValue());
    }
  }

  static String annotationStub(String name, String target, String body) {
    return "package core.framework.api.web.service;\nimport java.lang.annotation.*;\n@Target(" + target
        + ")\n@Retention(RetentionPolicy.RUNTIME)\npublic @interface " + name + " { " + body + " }\n";
  }
  static Proc run(List<String> command, Path cwd, long timeoutSeconds) throws Exception {
    int id = procCounter++;
    Path out = scratchDir.resolve("proc-" + id + ".out");
    Path err = scratchDir.resolve("proc-" + id + ".err");
    ProcessBuilder pb = new ProcessBuilder(command);
    pb.directory(cwd.toFile());
    pb.redirectOutput(out.toFile());
    pb.redirectError(err.toFile());
    Process process = pb.start();
    if (!process.waitFor(timeoutSeconds, TimeUnit.SECONDS)) {
      process.destroyForcibly();
      process.waitFor(10, TimeUnit.SECONDS);
      throw new IOException("command timed out after " + timeoutSeconds + "s: " + command.get(0));
    }
    return new Proc(process.exitValue(), Files.readString(out), Files.readString(err));
  }

  // java-lint (issue 011) and error-prone (issue 012) are absorbed into the Kyo CLI:
  // the suites run the packaged jar's subcommands so they exercise the same
  // entrypoint a user would.
  static String sha256Hex(Path file) throws IOException {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
    try (InputStream in = Files.newInputStream(file)) {
      byte[] buffer = new byte[65536];
      int read;
      while ((read = in.read(buffer)) >= 0) digest.update(buffer, 0, read);
    }
    StringBuilder hex = new StringBuilder();
    for (byte b : digest.digest()) hex.append(String.format("%02x", b));
    return hex.toString();
  }

  static Path packagedJar(Path root, Suite suite) throws IOException {
    if (candidateJar != null) {
      if (!Files.isRegularFile(candidateJar)) {
        suite.fail(suite.name + " suite candidate jar missing: " + candidateJar);
        return null;
      }
      String actual = sha256Hex(candidateJar);
      if (!actual.equals(candidateJarSha256)) {
        suite.fail(suite.name + " suite candidate jar digest mismatch for " + candidateJar
            + ": expected sha256 " + candidateJarSha256 + ", actual sha256 " + actual);
        return null;
      }
      return candidateJar;
    }
    Path target = root.resolve("modules/cli/target");
    Path jar = null;
    if (Files.isDirectory(target)) {
      try (Stream<Path> stream = Files.list(target)) {
        for (Path candidate : stream.toList()) {
          String name = candidate.getFileName().toString();
          if (!name.startsWith("fbr-gates-") || !name.endsWith(".jar")) continue;
          if (jar == null || Files.getLastModifiedTime(candidate).compareTo(Files.getLastModifiedTime(jar)) > 0) {
            jar = candidate;
          }
        }
      }
    }
    if (jar == null) {
      suite.fail(suite.name + " suite needs the packaged CLI jar; run `just package` first");
      return null;
    }
    long jarTime = Files.getLastModifiedTime(jar).toMillis();
    List<Path> inputRoots = List.of(
        root.resolve("modules/cli/src"),
        root.resolve("modules/engine/src"),
        root.resolve("modules/rules/src"),
        root.resolve("bleep.definition.yaml"));
    for (Path inputRoot : inputRoots) {
      if (!Files.exists(inputRoot)) continue;
      if (Files.isRegularFile(inputRoot)) {
        if (Files.getLastModifiedTime(inputRoot).toMillis() > jarTime) {
          suite.fail(suite.name + " suite jar is older than " + root.relativize(inputRoot) + "; run `just package` first");
          return null;
        }
        continue;
      }
      try (Stream<Path> stream = Files.walk(inputRoot)) {
        for (Path input : stream.filter(Files::isRegularFile).toList()) {
          if (Files.getLastModifiedTime(input).toMillis() > jarTime) {
            suite.fail(suite.name + " suite jar is older than " + root.relativize(input) + "; run `just package` first");
            return null;
          }
        }
      }
    }
    return jar;
  }

  static Proc runJavaLint(Path jar, List<String> args, Path cwd, long timeoutSeconds) throws Exception {
    List<String> command = new ArrayList<>(List.of("java", "-jar", jar.toString(), "java-lint"));
    command.addAll(args);
    return run(command, cwd, timeoutSeconds);
  }

  static Proc runErrorProne(Path jar, List<String> args, Path cwd, long timeoutSeconds) throws Exception {
    List<String> command = new ArrayList<>(List.of("java", "-jar", jar.toString(), "error-prone"));
    command.addAll(args);
    return run(command, cwd, timeoutSeconds);
  }

  static String sanitize(String text, Path stage) {
    String result = text.replaceAll("\\u001B\\[[0-9;]*m", "");
    if (stage != null) result = result.replace(stage.toString(), "<tmp>");
    return result;
  }

  static void deleteRecursively(Path dir) throws IOException {
    if (dir == null || !Files.exists(dir)) return;
    try (Stream<Path> stream = Files.walk(dir)) {
      for (Path p : stream.sorted(Comparator.reverseOrder()).toList()) Files.deleteIfExists(p);
    }
  }
}
