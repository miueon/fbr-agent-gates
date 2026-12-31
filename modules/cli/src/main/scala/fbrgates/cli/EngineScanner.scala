package fbrgates.cli
import kyo.*

import java.nio.file.Path

enum ScanOutcomeClass derives CanEqual:
  case Completed, Usage, EngineUnavailable, Help

final case class EngineScanResult(
    findings: List[Finding],
    diagnostics: List[String],
    outcomeClass: ScanOutcomeClass,
    exitFloor: Int
):

  def exitContribution: Int = outcomeClass match
    case ScanOutcomeClass.EngineUnavailable => ExitCodes.EngineUnavailable
    case ScanOutcomeClass.Usage             => ExitCodes.Usage
    case ScanOutcomeClass.Help              => ExitCodes.Clean
    case ScanOutcomeClass.Completed =>
      FindingAggregation.exitCode(exitFloor, findings, isEngineFailed = false)

object EngineScanner:

  def scanShape(args: ShapeArgs)(using Frame): EngineScanResult < Async =
    for
      invocationDir <- Sync.defer(java.nio.file.Paths.get("").toAbsolutePath.normalize())
      rawRun        <- ShapeEngine.run(args.files)
    yield
      // Completion before filtering (issue 048 A4): a broken native invocation
      // or malformed native result fails even if every finding would be
      // excluded. Raw identity is only filtered after successful completion.
      if rawRun.isEngineFailed then
        EngineScanResult(
          findings = Nil,
          diagnostics = rawRun.warningLines ++ rawRun.diagnostics,
          outcomeClass = ScanOutcomeClass.EngineUnavailable,
          exitFloor = ExitCodes.Clean
        )
      else
        val cliFiltered =
          if args.rules.isEmpty then rawRun.findings
          else rawRun.findings.filter(finding => args.rules.contains(finding.rule))
        ProjectPolicy.resolve(invocationDir) match
          case Result.Success(plan) if plan.configFile.isDefined =>
            EngineScanResult(
              findings = ShapePlanFilter.applyPlan(plan, args.rules, rawRun.findings),
              diagnostics = rawRun.warningLines ++ rawRun.diagnostics,
              outcomeClass = ScanOutcomeClass.Completed,
              exitFloor = ExitCodes.Clean
            )
          case Result.Failure(error) =>
            // Invalid policy surfaces at plan capability (A5): no findings are
            // emitted under an unvalidated plan; exit is Usage (2).
            EngineScanResult(
              findings = Nil,
              diagnostics = List(error.render),
              outcomeClass = ScanOutcomeClass.Usage,
              exitFloor = ExitCodes.Clean
            )
          case _ =>
            EngineScanResult(
              findings = cliFiltered,
              diagnostics = rawRun.warningLines ++ rawRun.diagnostics,
              outcomeClass = ScanOutcomeClass.Completed,
              exitFloor = ExitCodes.Clean
            )
        end match

  def scanJavaLint(args: List[String], root: Maybe[Path])(using Frame): EngineScanResult < Async =
    root match
      case Present(repoRoot) => JavaLintCommand.scanIn(args, repoRoot)
      case Absent            => JavaLintCommand.scan(args)

  def scanErrorProne(args: List[String], workDir: Maybe[kyo.Path])(using Frame): EngineScanResult < (Async & Sync) =
    ErrorProneCommand.scan(args, workDir)
end EngineScanner
