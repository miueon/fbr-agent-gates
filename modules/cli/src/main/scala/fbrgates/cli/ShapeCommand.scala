package fbrgates.cli
import caseapp.core.parser.Parser
import kyo.*

final case class ShapeArgs(format: FormatOption, files: List[String], rules: Set[String])

final case class ShapeOptions(
    format: String = "human",
    @caseapp.ExtraName("rule") rules: List[String] = Nil
)

object ShapeCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates shape [--format human|json] [--rules <id,...>] <files>..."
    )

  def parseArgs(args: List[String]): Result[CliOutcome, ShapeArgs] =
    if CliParsing.containsHelpToken(args) then Result.fail(CliArgs.helpOutcome(usageLines))
    else
      CliParsing.parse(args, Parser[ShapeOptions]).flatMap { (options, files) =>
        CliArgs.parseFormatValue(options.format).flatMap { format =>
          if files.isEmpty then Result.fail(CliArgs.usageOutcome("shape requires at least one file"))
          else Result.succeed(ShapeArgs(format, files, options.rules.flatMap(CliArgs.ruleIds).toSet))
        }
      }

  def run(args: List[String])(using Frame): CliOutcome < Async =
    parseArgs(args) match
      case Result.Failure(outcome) => Sync.defer(outcome)
      case Result.Success(shapeArgs) =>
        EngineScanner.scanShape(shapeArgs).map(result => exitOutcome(result, shapeArgs.format))

  private def exitOutcome(result: EngineScanResult, format: FormatOption): CliOutcome =
    val stdoutLines =
      result.findings.map(finding =>
        if format == FormatOption.Json then ReportRender.json(finding)
        else ReportRender.human(finding)
      )
    CliOutcome(result.exitContribution, stdoutLines, result.diagnostics)
end ShapeCommand
