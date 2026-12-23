package fbrgates.cli

import com.mylocal.linter.{JavaLint, JavaLintResult}
import com.mylocal.tooling.{LintFinding, ScanReport}
import kyo.*

object JavaLintCommand:

  def run(args: List[String])(using Frame): CliOutcome < Async =
    CliParsing.parseFormat(args) match
      case Result.Failure(formatOutcome)       => Sync.defer(formatOutcome)
      case Result.Success((format, remaining)) => scan(remaining).map(result => outcomeFor(result, format))

  private def outcomeFor(result: EngineScanResult, format: FormatOption): CliOutcome = result match
    case EngineScanResult(findings, diagnostics, ScanOutcomeClass.Help, _) =>
      CliOutcome(ExitCodes.Clean, diagnostics, Nil)
    case EngineScanResult(findings, diagnostics, ScanOutcomeClass.Completed, exitFloor) =>
      CliOutcome(
        FindingAggregation.exitCode(exitFloor, findings, isEngineFailed = false),
        findings.map(finding =>
          if format == FormatOption.Json then ReportRender.json(finding)
          else ReportRender.human(finding)
        ),
        diagnostics
      )
    case EngineScanResult(_, diagnostics, ScanOutcomeClass.Usage, _) =>
      CliOutcome(ExitCodes.Usage, Nil, diagnostics)
    case EngineScanResult(_, diagnostics, ScanOutcomeClass.EngineUnavailable, _) =>
      CliOutcome(ExitCodes.EngineUnavailable, Nil, diagnostics)

  def scan(args: List[String])(using Frame): EngineScanResult < Async =
    Abort.run[Any](JavaLint.invoke(args.toArray)).map {
      case Result.Success(result) => resultToScanResult(result)
      case Result.Failure(error)  => failedResult(error)
      case Result.Panic(error)    => failedResult(error)
    }

  private def resultToScanResult(result: JavaLintResult): EngineScanResult = result match
    case JavaLintResult.Help(lines) =>
      EngineScanResult(Nil, lines, ScanOutcomeClass.Help, ExitCodes.Clean)
    case JavaLintResult.Usage(lines) =>
      EngineScanResult(Nil, lines, ScanOutcomeClass.Usage, ExitCodes.Usage)
    case JavaLintResult.Incomplete(diagnostics) =>
      EngineScanResult(Nil, diagnostics, ScanOutcomeClass.EngineUnavailable, ExitCodes.EngineUnavailable)
    case JavaLintResult.Completed(report) =>
      EngineScanResult(
        findings = report.findings.map(toFinding).toList,
        diagnostics = report.errors.map(error => s"error: $error").toList,
        outcomeClass = ScanOutcomeClass.Completed,
        exitFloor = if report.hasFailures then ExitCodes.FindingsAtError else ExitCodes.Clean
      )

  private def failedResult(error: Any): EngineScanResult =
    val (name, message) = error match
      case t: Throwable => (t.getClass.getSimpleName, Maybe(t.getMessage).getOrElse(""))
      case other        => ("Unknown", String.valueOf(other))
    EngineScanResult(
      Nil,
      List(
        s"fbr-gates: java-lint engine failed ($name: $message); run from a Gradle repository root"
      ),
      ScanOutcomeClass.EngineUnavailable,
      ExitCodes.EngineUnavailable
    )

  def reportOutcome(report: ScanReport): CliOutcome =
    reportOutcome(report, FormatOption.Human)

  def reportOutcome(report: ScanReport, format: FormatOption): CliOutcome =
    val findings = report.findings.map(toFinding).toList
    CliOutcome(
      exitCode = FindingAggregation.exitCode(
        if report.hasFailures then ExitCodes.FindingsAtError else ExitCodes.Clean,
        findings,
        isEngineFailed = false
      ),
      stdout = findings.map(finding =>
        if format == FormatOption.Json then ReportRender.json(finding) else ReportRender.human(finding)
      ),
      stderr = report.errors.map(error => s"error: $error").toList
    )

  def toFinding(finding: LintFinding): Finding =
    Finding(
      file = finding.file,
      line = finding.line,
      span = Absent,
      rule = finding.rule,
      severity = if finding.severity == "warning" then Severity.Warning else Severity.Error,
      engine = EngineId.JavaLint,
      message = finding.message,
      witness = s"java-lint@${finding.rule}"
    )
end JavaLintCommand
