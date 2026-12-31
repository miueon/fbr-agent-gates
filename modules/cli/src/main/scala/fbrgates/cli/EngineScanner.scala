package fbrgates.cli
import kyo.*

import java.nio.file.{Path, Paths}

enum ScanOutcomeClass derives CanEqual:
  case Completed, Usage, EngineUnavailable, Help

final case class EngineScanResult(
    findings: List[Finding],
    diagnostics: List[String],
    outcomeClass: ScanOutcomeClass,
    exitFloor: Int
)

object EngineScanner:

  // The plan is resolved exactly once by the shared pipeline before any engine runs (issue 050);
  // this scanner only verifies raw completion, then applies the plan to completed findings.
  def scanShape(args: ShapeArgs, plan: ProjectPlan)(using Frame): EngineScanResult < Async =
    for
      invocationDir <- Sync.defer(java.nio.file.Paths.get("").toAbsolutePath.normalize())
      rawRun        <- ShapeEngine.run(args.files)
    yield
      if rawRun.isEngineFailed then
        EngineScanResult(
          findings = Nil,
          diagnostics = rawRun.warningLines ++ rawRun.diagnostics,
          outcomeClass = ScanOutcomeClass.EngineUnavailable,
          exitFloor = ExitCodes.Clean
        )
      else
        EngineScanResult(
          findings = ShapeIdentityAdapter.stamp(
            invocationDir,
            ShapePlanFilter.applyPlan(plan, args.rules, rawRun.findings)
          ),
          diagnostics = rawRun.warningLines ++ rawRun.diagnostics,
          outcomeClass = ScanOutcomeClass.Completed,
          exitFloor = ExitCodes.Clean
        )

  def scanJavaLint(args: List[String], root: Maybe[Path], plan: ProjectPlan)(using Frame): EngineScanResult < Async =
    root match
      case Present(repoRoot) => JavaLintCommand.scanWithPlan(args, repoRoot, plan)
      case Absent            => JavaLintCommand.scanWithPlan(args, Paths.get("").toAbsolutePath.normalize(), plan)

  def scanErrorProne(args: List[String], workDir: Maybe[kyo.Path], plan: ProjectPlan)(using
      Frame
  ): EngineScanResult < (Async & Sync) =
    ErrorProneCommand.scanWithPlan(args, workDir, plan)
end EngineScanner
