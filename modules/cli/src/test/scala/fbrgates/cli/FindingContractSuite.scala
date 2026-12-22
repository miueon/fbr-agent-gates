package fbrgates.cli

class FindingContractSuite extends munit.FunSuite:

  private val firstWitness = "shape-fixture:witness-a"
  private val secondWitness = "shape-fixture:witness-b"

  private def findingAtLine42(witness: String, severity: Severity): Finding =
    Finding(
      file = "src/main/java/app/Foo.java",
      line = 42,
      span = Some(SourceSpan(42, 3, 42, 9)),
      rule = "no-while-loop",
      severity = severity,
      engine = "shape",
      message = "while loop detected",
      witness = witness,
    )

  test("two same-line findings with different witnesses both survive aggregation and rendering"):
    val findings = List(
      findingAtLine42(firstWitness, Severity.Warning),
      findingAtLine42(secondWitness, Severity.Warning),
    )
    val rendered = Finding.renderAll(findings)
    assertEquals(rendered.size, 2)
    assert(rendered.head.contains(firstWitness))
    assert(rendered.last.contains(secondWitness))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = false), ExitCodes.Clean)

  test("an error-severity finding exits 1"):
    val findings = List(findingAtLine42(firstWitness, Severity.Error))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = false), ExitCodes.FindingsAtError)

  test("engine failure dominates earlier findings"):
    val findings = List(findingAtLine42(firstWitness, Severity.Error))
    assertEquals(FindingAggregation.exitCode(findings, isEngineFailed = true), ExitCodes.EngineUnavailable)
    assertEquals(FindingAggregation.exitCode(Nil, isEngineFailed = true), ExitCodes.EngineUnavailable)
