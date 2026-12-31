package fbrgates.cli

import com.mylocal.linter.{JavaLint, JavaLintResult}
import com.mylocal.tooling.{LintFinding, ScanReport}
import fbrgates.rules.{EngineId, Severity}
import kyo.*

import java.nio.file.{Path, Paths}

object JavaLintCommand:

  def run(args: List[String])(using Frame): CliOutcome < Async =
    CliParsing.parseFormat(args) match
      case Result.Failure(formatOutcome) => Sync.defer(formatOutcome)
      case Result.Success((format, remaining)) =>
        if ChangedFileSelector.containsChangedOption(remaining) && !CliParsing.containsHelpToken(remaining) then
          runChanged(remaining, format)
        else
          withResolved(Paths.get("").toAbsolutePath.normalize()) { resolved =>
            scanWithPlan(remaining, resolved.repoRoot, resolved.plan).map { result =>
              ScanPipeline.outcomeFor(result, format, resolved.baseline)
            }
          }

  private def runChanged(args: List[String], format: FormatOption)(using Frame): CliOutcome < Async =
    val stripped = ChangedFileSelector.withoutChangedOption(args)
    if ChangedFileSelector.explicitFileArguments(stripped).nonEmpty then Sync.defer(ChangedFileSelector.conflictOutcome)
    else
      withResolved(Paths.get("").toAbsolutePath.normalize()) { resolved =>
        for
          selection <- ChangedFileSelector.select(resolved.repoRoot)
          outcome <- selection match
            case Result.Failure(outcome) => Sync.defer(outcome)
            case Result.Success(selected) =>
              if selected.files.isEmpty then Sync.defer(ChangedFileSelector.emptyOutcome)
              else
                scanWithPlan(stripped ++ selected.files, selected.repoRoot, resolved.plan).map { result =>
                  ScanPipeline.outcomeFor(result, format, resolved.baseline)
                }
        yield outcome
      }

  private def withResolved(
      start: Path
  )(body: ResolvedPipeline => CliOutcome < Async)(using Frame): CliOutcome < Async =
    Sync.defer(ScanPipeline.resolve(start)).flatMap {
      case Result.Failure(error)    => Sync.defer(ScanPipeline.failureOutcome(error))
      case Result.Success(resolved) => body(resolved)
    }

  def outcomeFor(result: EngineScanResult, format: FormatOption): CliOutcome =
    ScanPipeline.outcomeFor(result, format, fbrgates.rules.IdentitySet.empty)

  def scan(args: List[String])(using Frame): EngineScanResult < Async =
    val invocationDir = Paths.get("").toAbsolutePath.normalize()
    withPlan(invocationDir, bindings => JavaLint.invokeIn(args.toArray, invocationDir, bindings))

  def scanIn(args: List[String], root: Path)(using Frame): EngineScanResult < Async =
    withPlan(root, bindings => JavaLint.invokeIn(args.toArray, root, bindings))

  def scanWithPlan(args: List[String], root: Path, plan: ProjectPlan)(using Frame): EngineScanResult < Async =
    scanEffect(JavaLint.invokeIn(args.toArray, root, JavaLintPolicyAdapter.bindingsFor(plan)))

  private def withPlan(
      root: Path,
      effect: Map[String, com.mylocal.linter.JavaLintRuleBinding] => JavaLintResult < Async
  )(using Frame): EngineScanResult < Async =
    ProjectPolicy.resolve(root) match
      case Result.Failure(error) =>
        Sync.defer(EngineScanResult(Nil, List(error.render), ScanOutcomeClass.Usage, ExitCodes.Usage))
      case Result.Success(plan) => scanEffect(effect(JavaLintPolicyAdapter.bindingsFor(plan)))

  private def scanEffect(effect: JavaLintResult < Async)(using Frame): EngineScanResult < Async =
    Abort.run[Any](effect).map {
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
        exitFloor = effectiveExitFloor(report)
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

  private def effectiveExitFloor(report: ScanReport): Int =
    if report.errors.nonEmpty || report.findings.exists(_.severity == Severity.Error) then ExitCodes.FindingsAtError
    else ExitCodes.Clean

  def reportOutcome(report: ScanReport, format: FormatOption): CliOutcome =
    val findings = report.findings.map(toFinding).toList
    CliOutcome(
      exitCode = FindingAggregation.exitCode(
        effectiveExitFloor(report),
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
      severity = finding.severity,
      engine = EngineId.JavaLint,
      message = finding.message,
      witness = s"java-lint@${finding.rule}",
      semanticIdentity = finding.identity
    )
end JavaLintCommand
