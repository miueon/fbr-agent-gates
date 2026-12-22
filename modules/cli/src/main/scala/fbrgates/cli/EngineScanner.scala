package fbrgates.cli

enum ScanOutcomeClass derives CanEqual:
  case Completed, Usage, EngineUnavailable, Help

final case class EngineScanResult(
    findings: List[Finding],
    diagnostics: List[String],
    outcomeClass: ScanOutcomeClass,
    exitFloor: Int,
):

  def exitContribution: Int = outcomeClass match
    case ScanOutcomeClass.EngineUnavailable => ExitCodes.EngineUnavailable
    case ScanOutcomeClass.Usage             => ExitCodes.Usage
    case ScanOutcomeClass.Help              => ExitCodes.Clean
    case ScanOutcomeClass.Completed =>
      FindingAggregation.exitCode(exitFloor, findings, isEngineFailed = false)

object EngineScanner:

  def scanShape(args: ShapeArgs): EngineScanResult =
    val run = ShapeEngine.run(args.files)
    val filtered =
      if args.rules.isEmpty then run.findings
      else run.findings.filter(finding => args.rules.contains(finding.rule))
    EngineScanResult(
      findings = filtered,
      diagnostics = run.warningLines ++ run.diagnostics,
      outcomeClass =
        if run.isEngineFailed then ScanOutcomeClass.EngineUnavailable else ScanOutcomeClass.Completed,
      exitFloor = ExitCodes.Clean,
    )

  def scanJavaLint(args: List[String]): EngineScanResult =
    JavaLintCommand.scan(args)

  def scanErrorProne(args: List[String]): EngineScanResult =
    ErrorProneCommand.scan(args)
