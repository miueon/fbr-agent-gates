package fbrgates.cli

import com.mylocal.linter.JavaLint
import com.mylocal.linter.JavaLintResult
import com.mylocal.tooling.LintFinding
import com.mylocal.tooling.ScanReport

object JavaLintCommand:

  def run(args: List[String]): CliOutcome =
    JavaLint.invoke(args.toArray) match
      case JavaLintResult.Help(lines) => CliOutcome(ExitCodes.Clean, lines, Nil)
      case JavaLintResult.Usage(lines) => CliOutcome(ExitCodes.Usage, Nil, lines)
      case JavaLintResult.Incomplete(diagnostics) => CliOutcome(ExitCodes.EngineUnavailable, Nil, diagnostics)
      case JavaLintResult.Completed(report) => reportOutcome(report)

  def reportOutcome(report: ScanReport): CliOutcome =
    CliOutcome(
      exitCode = if report.hasFailures then ExitCodes.FindingsAtError else ExitCodes.Clean,
      stdout = report.findings.map(finding => ReportRender.human(toFinding(finding))).toList,
      stderr = report.errors.map(error => s"error: $error").toList,
    )

  def toFinding(finding: LintFinding): Finding =
    Finding(
      file = finding.file,
      line = finding.line,
      span = None,
      rule = finding.rule,
      severity = if finding.severity == "warning" then Severity.Warning else Severity.Error,
      engine = "java-lint",
      message = finding.message,
      witness = s"java-lint@${finding.rule}",
    )
