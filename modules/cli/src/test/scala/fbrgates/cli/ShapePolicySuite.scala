package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Maybe, Present}

import java.nio.file.{Files, Path, Paths}

class ShapePolicySuite extends munit.FunSuite:

  private def finding(file: String, rule: String, severity: Severity, line: Int, column: Int): Finding =
    Finding(
      file = file,
      line = line,
      span = Present(SourceSpan(line, column, line, column + 1)),
      rule = rule,
      severity = severity,
      engine = EngineId.AstGrep,
      message = "probe message",
      witness = "ast-grep@0.45.3"
    )

  private def resolved(
      ruleId: String,
      isEnabled: Boolean = true,
      severity: Severity = Severity.Warning,
      include: List[String] = Nil,
      exclude: List[String] = Nil
  ): ((EngineId, String), ResolvedRule) =
    (EngineId.AstGrep, ruleId) -> ResolvedRule(
      EngineId.AstGrep,
      ruleId,
      isEnabled,
      severity,
      include,
      exclude,
      Map.empty
    )

  private def plan(rules: Map[(EngineId, String), ResolvedRule]): ProjectPlan =
    ProjectPlan(Present(Paths.get(".fbr-gates.json")), rules)

  test("promoted hint severity blocks and excluded neighbor disappears (A1)"):
    val p = plan(
      Map(
        resolved("no-single-letter-semantic-local", severity = Severity.Error) match
          case (k, v) => k -> v,
        resolved("no-while-loop", exclude = List("src/main/java/app/**")) match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Probe.java", "no-while-loop", Severity.Warning, 7, 5),
      finding("src/main/java/other/Probe.java", "no-while-loop", Severity.Warning, 7, 5)
    )
    val out = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(
      out.map(f => (f.rule, f.file, f.severity)),
      List(
        ("no-single-letter-semantic-local", "src/main/java/app/Probe.java", Severity.Error),
        ("no-while-loop", "src/main/java/other/Probe.java", Severity.Warning)
      )
    )
    assertEquals(
      FindingAggregation.exitCode(nilExitFloor, out, isEngineFailed = false),
      ExitCodes.FindingsAtError
    )

  private def nilExitFloor: Int = ExitCodes.Clean

  test("disabled rule never re-enabled by CLI selection and empty selection semantics (A2)"):
    val p = plan(
      Map(
        resolved("no-single-letter-semantic-local", isEnabled = false) match
          case (k, v) => k -> v,
        resolved("no-while-loop") match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Probe.java", "no-while-loop", Severity.Warning, 7, 5)
    )
    val cliChosen = ShapePlanFilter.applyPlan(p, Set("no-single-letter-semantic-local"), findings)
    assertEquals(cliChosen, Nil)
    val allEnabled = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(allEnabled.map(_.rule), List("no-while-loop"))

  test("include list restricts and exclusions win over includes (A1)"):
    val p = plan(
      Map(
        resolved(
          "no-single-letter-semantic-local",
          include = List("src/main/java/app/**"),
          exclude = List("src/main/java/app/Skip.java")
        ) match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Kept.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Skip.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/other/Out.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9)
    )
    val out = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(out.map(_.file), List("src/main/java/app/Kept.java"))

  test("line movement preserves semantic identity and message text is excluded (A3)"):
    val before    = finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9)
    val moved     = before.copy(line = 40, span = Present(SourceSpan(40, 9, 40, 10)), message = "reworded message")
    val keyBefore = FindingKeyProvider.keyOf(before)
    val keyMoved  = FindingKeyProvider.keyOf(moved)
    assertEquals(keyMoved, keyBefore)
    assertEquals(keyBefore.render, "ast-grep:no-single-letter-semantic-local:src/main/java/app/Probe.java@9")
    val otherColumn = before.copy(span = Present(SourceSpan(4, 13, 4, 14)))
    assert(FindingKeyProvider.keyOf(otherColumn) != keyBefore)

  test("normalization keeps repo-relative identity through decode (A4 identity)"):
    assertEquals(FindingNormalization.normalizePath("./src/main/java/app/Probe.java"), "src/main/java/app/Probe.java")
    assertEquals(
      FindingNormalization.normalizePath("src//main/./java/app/../app/Probe.java"),
      "src/main/java/app/Probe.java"
    )
    val line =
      """{"file":"./src/main/java/app/Probe.java","ruleId":"no-single-letter-semantic-local","severity":"hint","message":"m","range":{"start":{"line":3,"column":8},"end":{"line":3,"column":9}}}"""
    val decoded = AstGrepFinding.parseLine(line, "ast-grep@0.45.3")
    assert(decoded.isDefined)
    assertEquals(decoded.get.file, "src/main/java/app/Probe.java")
    assertEquals(decoded.get.rule, "no-single-letter-semantic-local")

  test("malformed native result never becomes a finding (A4 decode rejection)"):
    assertEquals(AstGrepFinding.parseLine("""{"file":""", "w"), Absent)
    assertEquals(
      AstGrepFinding.parseLine("""{"file":"src/A.java","ruleId":"","severity":"error"}""", "w"),
      Absent
    )

  test("unsupported predicate option rejected at plan capability (A5, surfaced not re-decoded)"):
    val root = Files.createTempDirectory("fbrgates-shape-policy-")
    try
      Files.createDirectory(root.resolve(".git"))
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"ast-grep\":{\"no-single-letter-semantic-local\":{\"bogusOption\":true}}}}"
      )
      ProjectPolicy.resolve(root) match
        case kyo.Result.Failure(error) =>
          assert(error.key.contains("bogusOption"), error.key)
        case kyo.Result.Success(_) => fail("unsupported option must be rejected at plan validation")
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()
end ShapePolicySuite
