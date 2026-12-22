import java.io.IOException;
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

// Rule regression harness (issue 007). One command, three suites:
//   ast-grep    rules/test declarations + snapshots, completeness over rules/sg_rules
//   java-lint   engine/fixtures/java-lint batch against rules-test-expectations.csv
//   error-prone engine/fixtures/error-prone batch against the same expectations file
//   rule-ledger every corpus id live exactly once per engine; retired rows have no corpus
// The two engine suites run in a synthetic Gradle root staged under a temp dir:
// settings.gradle.kts + build.gradle.kts satisfy RepoMetadata, fixtures are copied
// to tools/fixtures/<engine>/ (the upstream layout the engines special-case),
// and error-prone additionally gets minimal core.framework stub sources under the
// synthetic module source root so symbol resolution needs no application repo.
public class RulesTest {

  // Rules that cannot fire on any input with the pinned ast-grep 0.45.3: their
  // has/inside clauses cross more than one tree level without stopBy: end, which
  // the default neighbor search never reaches. All recorded zero findings in the
  // 004 census. The suite asserts this dead state explicitly per rule; if a rule
  // starts firing, the harness fails and the rule must be reclassified.
  // shape-service-forbid-thin-service-relay left this set in issue 008: its rule
  // file was retired (the ledger records java-lint as the live owner), so it is
  // neither active nor dead-classified anymore.
  static final Set<String> DEAD_AST_GREP_RULES = new TreeSet<>(List.of(
      "no-boolean-flag-state",
      "shape-column-projection-class-name-must-end-with-view",
      "shape-column-projection-must-be-in-domain-view",
      "shape-property-annotation-forbidden-in-domain"));

  // Catalog ids with no positive fixture anywhere (no upstream fixture exists).
  static final Set<String> JL_UNCOVERED = new TreeSet<>(List.of("NO_SYSTEM_OUT"));
  static final Set<String> EP_UNCOVERED = new TreeSet<>(List.of(
      "NO_IMPERATIVE_FOR_LOOPS", "NO_SYSTEM_OUT_IN_PRODUCTION"));

  static final Map<String, String> EP_BUG_PATTERN_TO_DISPLAY = Map.ofEntries(
      Map.entry("NO_SYSTEM_OUT_IN_PRODUCTION", "NO_SYSTEM_OUT_IN_PRODUCTION"),
      Map.entry("NO_IMPERATIVE_FOR_LOOPS", "NO_IMPERATIVE_FOR_LOOPS"),
      Map.entry("NO_PARAMETER_MUTATION", "no-parameter-mutation"),
      Map.entry("NO_BOOLEAN_FLAG_STATE", "no-boolean-flag-state"),
      Map.entry("NO_MUTABLE_ACCUMULATOR", "no-mutable-accumulator"),
      Map.entry("NO_PRODUCTION_RECURSION", "no-production-recursion"),
      Map.entry("NO_MISPLACED_OWNED_EXCEPTION", "no-misplaced-owned-exception"),
      Map.entry("NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE", "no-owned-exception-without-errorcode"),
      Map.entry("NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION", "no-notnull-field-unassigned-before-validation"),
      Map.entry("NO_MUTATION_ONLY_LOCAL", "no-mutation-only-local"));

  record Proc(int exit, String stdout, String stderr) {}

  record Expectation(String engine, String file, String kind, String rule, TreeSet<Integer> lines) {}

  static final class Suite {
    final String name;
    String okLine;
    final List<String> failures = new ArrayList<>();
    Suite(String name) { this.name = name; }
    void fail(String message) { failures.add(message); }
  }

  static int procCounter;
  static Path scratchDir;

  public static void main(String[] args) {
    int exit;
    try {
      exit = run();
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
    List<String> liveIds = activeIds.stream().filter(id -> !DEAD_AST_GREP_RULES.contains(id)).toList();
    for (String id : DEAD_AST_GREP_RULES) {
      if (!activeIds.contains(id)) suite.fail("dead-classified rule " + id + " is not an active rule");
    }
    if (suite.failures.isEmpty()) {
      Proc live = run(List.of("ast-grep", "test", "-c", "rules/sgconfig.yml", "--color=never",
          "-f", String.join("|", liveIds)), root, 300);
      Matcher passed = Pattern.compile("(\\d+) passed").matcher(live.stdout());
      boolean countOk = passed.find() && Integer.parseInt(passed.group(1)) == liveIds.size();
      if (live.exit() != 0 || !countOk) {
        suite.fail("live ast-grep test run failed (exit " + live.exit() + ")");
        live.stdout().lines().filter(l -> l.contains("FAIL") || l.startsWith("["))
            .forEach(l -> suite.fail("ast-grep: " + l.strip()));
      }
    }
    for (String id : DEAD_AST_GREP_RULES) {
      if (!declared.containsKey(id)) continue;
      Proc dead = run(List.of("ast-grep", "test", "-c", "rules/sgconfig.yml", "--color=never",
          "-f", "^" + id + "$"), root, 120);
      String combined = dead.stdout() + dead.stderr();
      if (dead.exit() == 0) {
        suite.fail("dead-classified rule " + id + " now passes; reclassify it as live and generate its snapshot");
      } else if (!combined.contains("[Missing]") || !combined.contains("FAIL " + id)) {
        suite.fail("dead-classified rule " + id + " fails in an unexpected way (exit " + dead.exit() + ")");
      }
    }
    if (suite.failures.isEmpty()) {
      suite.okLine = "ast-grep: " + activeIds.size() + " rules, " + cases + " cases, ok ("
          + liveIds.size() + " live, " + DEAD_AST_GREP_RULES.size() + " dead-classified: "
          + String.join(", ", DEAD_AST_GREP_RULES) + ")";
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
    List<String> catalog = catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/linter/JavaLint.scala"),
        Pattern.compile("(?m)^\\s+id = \"([^\"]+)\""));
    List<Expectation> expectations = expectations("java-lint", root, suite);
    Path stage = stageFixtureRoot(root, "java-lint", "java-lint");
    List<String> files = fixtureFiles(stage, "java-lint");
    Map<String, Map<String, TreeSet<Integer>>> actual = new TreeMap<>();
    Path jar = javaLintJar(root, suite);
    if (jar == null) return suite;
    List<String> args = new ArrayList<>(files);
    Proc proc = runJavaLint(jar, args, stage, 900);
    Pattern finding = Pattern.compile("^tools/fixtures/java-lint/([^:]+):(\\d+): (\\S+) \\(([a-z]+)\\)");
    for (String line : proc.stdout().split("\\n")) {
      Matcher m = finding.matcher(line);
      if (m.find()) {
        actual.computeIfAbsent(m.group(1), k -> new TreeMap<>())
            .computeIfAbsent(m.group(3), k -> new TreeSet<>()).add(Integer.parseInt(m.group(2)));
      }
    }
    for (String line : proc.stderr().split("\\n")) {
      if (line.startsWith("error:")) suite.fail("java-lint engine error: " + line);
    }
    int cases = compareExpectations("java-lint", expectations, catalog, JL_UNCOVERED, actual, root, suite);
    if (suite.failures.isEmpty()) {
      suite.okLine = "java-lint: " + catalog.size() + " rules, " + files.size() + " files, " + cases
          + " cases, ok (uncovered: " + String.join(", ", JL_UNCOVERED) + ")";
    }
    return suite;
  }

  static Suite errorProneSuite(Path root) throws Exception {
    Suite suite = new Suite("error-prone");
    List<String> catalog = catalogIds(root.resolve("engine/scala-cli/ErrorProneLocal.scala"),
        Pattern.compile("displayId = \"([^\"]+)\""));
    List<Expectation> expectations = expectations("error-prone", root, suite);
    Path stage = stageFixtureRoot(root, "error-prone", "error-prone");
    stageStubs(stage);
    List<String> files = fixtureFiles(stage, "error-prone");
    Map<String, Map<String, TreeSet<Integer>>> actual = new TreeMap<>();
    List<String> args = new ArrayList<>(List.of("--module", ":backend:fixtures"));
    args.addAll(files);
    Proc proc = runEngine(root.resolve("engine/scala-cli/error-prone-scan.sc"), args, stage, 900);
    Pattern finding = Pattern.compile("^tools/fixtures/error-prone/(.+):(\\d+): ([A-Z_]+): ");
    for (String line : proc.stdout().split("\\n")) {
      if (line.startsWith("    (see https://")) continue;
      Matcher m = finding.matcher(line);
      if (m.find()) {
        String display = EP_BUG_PATTERN_TO_DISPLAY.get(m.group(3));
        if (display == null) {
          suite.fail("error-prone unmapped check " + m.group(3) + " in " + m.group(1) + ":" + m.group(2));
          continue;
        }
        actual.computeIfAbsent(m.group(1), k -> new TreeMap<>())
            .computeIfAbsent(display, k -> new TreeSet<>()).add(Integer.parseInt(m.group(2)));
      } else if (line.startsWith("error:") || line.contains(": error: ")) {
        suite.fail("error-prone engine error: " + line.replace(stage.toString(), "<tmp>"));
      }
    }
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
        "java-lint", new TreeSet<>(catalogIds(root.resolve("modules/engine/src/main/scala/com/mylocal/linter/JavaLint.scala"),
            Pattern.compile("(?m)^\\s+id = \"([^\"]+)\""))),
        "error-prone", new TreeSet<>(catalogIds(root.resolve("engine/scala-cli/ErrorProneLocal.scala"),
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
      if (!f[4].matches("issue:\\d+")) {
        suite.fail("rule-ledger: rule " + id + " has owner_issue " + f[4] + ", expected issue:NNN");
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

  static List<String> catalogIds(Path source, Pattern pattern) throws IOException {
    List<String> ids = new ArrayList<>();
    Matcher m = pattern.matcher(Files.readString(source));
    while (m.find()) ids.add(m.group(1));
    return ids;
  }

  static List<Expectation> expectations(String engine, Path root, Suite suite) throws IOException {
    Path file = root.resolve("engine/fixtures/rules-test-expectations.csv");
    List<Expectation> rows = new ArrayList<>();
    List<String> lines = Files.readString(file).lines().toList();
    if (lines.isEmpty() || !lines.get(0).equals("engine,file,kind,rule,lines,note")) {
      suite.fail(engine + ": expectations header mismatch in rules-test-expectations.csv");
      return rows;
    }
    for (int i = 1; i < lines.size(); i++) {
      String line = lines.get(i);
      if (line.isBlank()) continue;
      String[] f = line.split(",", -1);
      if (f.length != 6) {
        suite.fail(engine + ": malformed expectations row " + (i + 1) + " in rules-test-expectations.csv");
        continue;
      }
      if (!f[0].equals(engine)) continue;
      TreeSet<Integer> expected = new TreeSet<>();
      if (!f[4].equals("-")) {
        for (String n : f[4].split(";")) expected.add(Integer.parseInt(n));
      }
      rows.add(new Expectation(f[0], f[1], f[2], f[3], expected));
    }
    return rows;
  }

  static int compareExpectations(String engine, List<Expectation> rows, List<String> catalog,
      Set<String> uncoveredAllowed, Map<String, Map<String, TreeSet<Integer>>> actual,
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
      if (!row.rule().equals("-") && !catalog.contains(row.rule())) {
        suite.fail(engine + ": expectation names unknown rule " + row.rule() + " for " + row.file());
      }
      if (row.kind().equals("positive") && row.lines().isEmpty()) {
        suite.fail(engine + ": positive expectation without lines for " + row.file() + " rule " + row.rule());
      }
      if (row.kind().equals("negative") && !row.lines().isEmpty()) {
        suite.fail(engine + ": negative expectation with lines for " + row.file() + " rule " + row.rule());
      }
      switch (row.kind()) {
        case "positive", "negative", "support", "defect", "orphan" -> {}
        default -> suite.fail(engine + ": unknown kind " + row.kind() + " for " + row.file());
      }
    }
    try (Stream<Path> stream = Files.walk(fixtureRoot)) {
      for (Path p : stream.filter(p -> p.getFileName().toString().endsWith(".java")).sorted().toList()) {
        String rel = fixtureRoot.relativize(p).toString().replace('\\', '/');
        if (!classified.contains(rel)) suite.fail(engine + ": fixture " + rel + " has no expectation row");
      }
    }
    for (Expectation row : byKey.values()) {
      if (row.rule().equals("-")) continue;
      TreeSet<Integer> found = actual.getOrDefault(row.file(), Map.of()).getOrDefault(row.rule(), new TreeSet<>());
      if (!found.equals(row.lines())) {
        suite.fail(engine + ": " + row.file() + ": rule " + row.rule() + " expected lines "
            + row.lines() + " but found " + found);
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

  // java-lint is absorbed into the Kyo CLI (issue 011): the suite runs the packaged
  // jar's java-lint subcommand so it exercises the same entrypoint a user would.
  static Path javaLintJar(Path root, Suite suite) throws IOException {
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
      suite.fail("java-lint suite needs the packaged CLI jar; run `just package` first");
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
          suite.fail("java-lint suite jar is older than " + root.relativize(inputRoot) + "; run `just package` first");
          return null;
        }
        continue;
      }
      try (Stream<Path> stream = Files.walk(inputRoot)) {
        for (Path input : stream.filter(Files::isRegularFile).toList()) {
          if (Files.getLastModifiedTime(input).toMillis() > jarTime) {
            suite.fail("java-lint suite jar is older than " + root.relativize(input) + "; run `just package` first");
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

  static Proc runEngine(Path script, List<String> args, Path cwd, long timeoutSeconds) throws Exception {
    List<String> direct = new ArrayList<>(List.of(script.toString()));
    direct.addAll(args);
    try {
      return run(direct, cwd, timeoutSeconds);
    } catch (IOException e) {
      List<String> viaScalaCli = new ArrayList<>(List.of("scala-cli", "run", script.toString(), "--"));
      viaScalaCli.addAll(args);
      return run(viaScalaCli, cwd, timeoutSeconds);
    }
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
