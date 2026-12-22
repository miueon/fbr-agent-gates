package fbrgates.cli

final case class ShapeArgs(format: FormatOption, files: List[String], rules: Set[String])

object ShapeCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates shape [--format human|json] [--rules <id,...>] <files>...",
    )

  def parseArgs(args: List[String]): Either[CliOutcome, ShapeArgs] =
    CliArgs
      .scan(args, usageLines, "shape requires at least one file", allowsModule = false)
      .map(scanned => ShapeArgs(scanned.format, scanned.files, scanned.rules.getOrElse(Set.empty)))

  def run(args: List[String]): CliOutcome =
    parseArgs(args) match
      case Left(outcome) => outcome
      case Right(shapeArgs) =>
        val result = EngineScanner.scanShape(shapeArgs)
        exitOutcome(result, shapeArgs.format)

  private def exitOutcome(result: EngineScanResult, format: FormatOption): CliOutcome =
    val stdoutLines =
      result.findings.map(finding =>
        if format == FormatOption.Json then ReportRender.json(finding)
        else ReportRender.human(finding)
      )
    CliOutcome(result.exitContribution, stdoutLines, result.diagnostics)
