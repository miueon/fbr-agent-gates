package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.Present

class FindingContractSuite extends munit.FunSuite:

  private val firstWitness  = "shape-fixture:witness-a"
  private val secondWitness = "shape-fixture:witness-b"

  private def findingAtLine42(witness: String, severity: Severity): Finding =
    Finding(
      file = "src/main/java/app/Foo.java",
      line = 42,
      span = Present(SourceSpan(42, 3, 42, 9)),
      rule = "no-while-loop",
      severity = severity,
      engine = EngineId.AstGrep,
      message = "while loop detected",
      witness = witness
    )

  test("two same-line findings with different witnesses both survive aggregation and rendering"):
    val findings = List(
      findingAtLine42(firstWitness, Severity.Warning),
      findingAtLine42(secondWitness, Severity.Warning)
    )
    val rendered = findings.map(finding => ReportRender.human(finding))
    assertEquals(rendered.size, 2)
    assert(rendered.head.contains("no-while-loop (warning, ast-grep)"))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = false), ExitCodes.Clean)

  test("an error-severity finding exits 1"):
    val findings = List(findingAtLine42(firstWitness, Severity.Error))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = false), ExitCodes.FindingsAtError)

  test("engine failure dominates earlier findings"):
    val findings = List(findingAtLine42(firstWitness, Severity.Error))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = true), ExitCodes.EngineUnavailable)
    assertEquals(FindingAggregation.exitCode(Nil, isEngineFailed = true), ExitCodes.EngineUnavailable)

  test("exit precedence is total: 3 dominates 2 dominates 1 dominates 0"):
    assertEquals(ExitPrecedence.worst(List(0, 1, 2, 3)), 3)
    assertEquals(ExitPrecedence.worst(List(0, 1, 2)), 2)
    assertEquals(ExitPrecedence.worst(List(1, 0)), 1)
    assertEquals(ExitPrecedence.worst(List(0, 0)), 0)
    assertEquals(ExitPrecedence.worst(List(1, 3)), 3)
    assertEquals(ExitPrecedence.worst(List(2, 1)), 2)

  test("dedupe collapses only exact-equal records; same key with a different message is retained"):
    val base                    = findingAtLine42(firstWitness, Severity.Warning)
    val exactCopy               = base.copy()
    val sameKeyDifferentMessage = base.copy(message = "a different rendering of the same witness")
    val differentWitness        = findingAtLine42(secondWitness, Severity.Warning)
    val differentSpan           = base.copy(span = Present(SourceSpan(42, 10, 42, 16)))
    val differentSeverity       = findingAtLine42(firstWitness, Severity.Error)
    val differentEngine         = base.copy(engine = EngineId.JavaLint)
    val deduped = FindingPipeline.dedupe(
      List(
        base,
        exactCopy,
        sameKeyDifferentMessage,
        differentWitness,
        differentSpan,
        differentSeverity,
        differentEngine
      )
    )
    assertEquals(deduped.size, 6)
    assertEquals(deduped.head, base)

  test("sort orders by file, line, rule, engine then witness"):
    val laterFile         = findingAtLine42(firstWitness, Severity.Warning).copy(file = "src/main/java/app/Zoo.java")
    val earlierLine       = findingAtLine42(firstWitness, Severity.Warning).copy(line = 7)
    val secondWitnessAt42 = findingAtLine42(secondWitness, Severity.Warning)
    val base              = findingAtLine42(firstWitness, Severity.Warning)
    val javaLintAt42      = base.copy(engine = EngineId.JavaLint)
    val sorted            = FindingPipeline.sort(List(laterFile, earlierLine, secondWitnessAt42, javaLintAt42, base))
    assertEquals(sorted.map(_.file).head, "src/main/java/app/Foo.java")
    assertEquals(sorted.map(_.line), List(7, 42, 42, 42, 42))
    assertEquals(sorted.last.file, "src/main/java/app/Zoo.java")
    assertEquals(
      sorted.filter(_.line == 42).map(finding => (finding.file, finding.engine.render, finding.witness)),
      List(
        ("src/main/java/app/Foo.java", "ast-grep", firstWitness),
        ("src/main/java/app/Foo.java", "ast-grep", secondWitness),
        ("src/main/java/app/Foo.java", "java-lint", firstWitness),
        ("src/main/java/app/Zoo.java", "ast-grep", firstWitness)
      )
    )
end FindingContractSuite
