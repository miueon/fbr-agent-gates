package fbrgates.cli
import com.mylocal.linter.JavaLint
import com.mylocal.tooling.{LintFinding, ScanReport}
import fbrgates.rules.{EngineId, Severity}
import kyo.Absent

class JavaLintCommandSuite extends munit.FunSuite:

  test("--help lists the wave-2 java-lint rule catalog and exits 0"):
    val outcome = TestRuntime.runAsync(JavaLintCommand.run(List("--help")))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    val ruleLines  = outcome.stdout.filter(_.startsWith("  - "))
    val catalogIds = JavaLint.catalogRuleIds
    assertEquals(ruleLines.size, catalogIds.size)
    assertEquals(ruleLines.distinct.size, ruleLines.size)
    assert(catalogIds.forall(id => ruleLines.exists(_.contains(id))))
    val text = ruleLines.mkString("\n")
    assert(text.contains("no-fully-qualified-names-in-code"))
    assert(text.contains("NO_SYSTEM_OUT"))
    assert(text.contains("shape-service-forbid-trivial-converter-wrapper"))

  test("a finding maps to the 009 record with the java-lint rule witness and no invented span"):
    val mapped = JavaLintCommand.toFinding(
      LintFinding("backend/A.java", 12, "prefer-strings-format", "Use format.", Severity.Warning)
    )
    assertEquals(mapped.file, "backend/A.java")
    assertEquals(mapped.line, 12)
    assertEquals(mapped.span, Absent)
    assertEquals(mapped.severity, Severity.Warning)
    assertEquals(mapped.engine, EngineId.JavaLint)
    assertEquals(mapped.witness, "java-lint@prefer-strings-format")
    assertEquals(mapped.message, "Use format.")
    assertEquals(
      JavaLintCommand.toFinding(LintFinding("B.java", 3, "NO_SYSTEM_OUT", "No.", Severity.Error)).severity,
      Severity.Error
    )

  test("report exit follows the CLI contract: error findings 1, warnings-only 0"):
    val warningOnly = JavaLintCommand.reportOutcome(
      ScanReport(List(LintFinding("A.java", 1, "logger-field-shape", "Shape.", Severity.Warning)))
    )
    assertEquals(warningOnly.exitCode, ExitCodes.Clean)
    assertEquals(warningOnly.stderr, Nil)
    val errorFinding = JavaLintCommand.reportOutcome(
      ScanReport(List(LintFinding("A.java", 1, "NO_SYSTEM_OUT", "No.", Severity.Error)))
    )
    assertEquals(errorFinding.exitCode, ExitCodes.FindingsAtError)

  test("scan errors exit 1 and stay off stdout"):
    val withError = JavaLintCommand.reportOutcome(ScanReport(Nil, List("File not found: --rule")))
    assertEquals(withError.exitCode, ExitCodes.FindingsAtError)
    assertEquals(withError.stdout, Nil)
    assertEquals(withError.stderr, List("error: File not found: --rule"))
end JavaLintCommandSuite
