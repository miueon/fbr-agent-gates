package fbrgates.cli
import caseapp.core.parser.Parser
import kyo.*

final case class ShapeArgs(format: FormatOption, files: List[String], rules: Set[String], changed: Boolean)

final case class ShapeOptions(
    format: String = "human",
    @caseapp.ExtraName("rule") rules: List[String] = Nil,
    changed: Boolean = false
)

object ShapeCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates shape [--format human|json] [--rules <id,...>] [--changed] <files>...",
      "Runs the embedded ast-grep shape rules over the given files (at least one file is",
      "required) and reports findings as <file>:<line>: <rule> (<severity>, ast-grep)",
      "<message>, or one JSON object per finding with --format json. --rules restricts",
      "the output to the comma-separated ids (see rules list --engine ast-grep) and may",
      "be repeated.",
      "",
      "--changed selects the files itself instead of naming them: staged and unstaged",
      "changes relative to HEAD plus non-ignored untracked files, deduplicated, keeping",
      "only existing .java files (committed changes are excluded; the baseline is HEAD).",
      "It cannot be combined with explicit file paths. An empty selection exits 0",
      "without running any engine and reports 'no applicable .java files changed",
      "relative to HEAD' on stderr; a Git discovery or command failure fails closed",
      "with exit 3 on stderr.",
      "",
      "Examples:",
      "  ./lint.sh shape <files>...",
      "  ./lint.sh shape --changed",
      "  ./lint.sh shape --format json --rules no-while-loop <files>...",
      ""
    ) ++ CliArgs.exitCodeLines

  def parseArgs(args: List[String]): Result[CliOutcome, ShapeArgs] =
    if CliParsing.containsHelpToken(args) then Result.fail(CliArgs.helpOutcome(usageLines))
    else
      CliParsing.parse(args, Parser[ShapeOptions]).flatMap { (options, files) =>
        CliArgs.parseFormatValue(options.format).flatMap { format =>
          if options.changed && files.nonEmpty then Result.fail(ChangedFileSelector.conflictOutcome)
          else if files.isEmpty && !options.changed then
            Result.fail(CliArgs.usageOutcome("shape requires at least one file"))
          else
            Result.succeed(
              ShapeArgs(format, files, options.rules.flatMap(CliArgs.ruleIds).toSet, options.changed)
            )
        }
      }

  def run(args: List[String])(using Frame): CliOutcome < Async =
    parseArgs(args) match
      case Result.Failure(outcome) => Sync.defer(outcome)
      case Result.Success(shapeArgs) =>
        withResolved { resolved =>
          if shapeArgs.changed then runChanged(shapeArgs, resolved)
          else
            EngineScanner.scanShape(shapeArgs, resolved.plan).map { result =>
              ScanPipeline.outcomeFor(result, shapeArgs.format, resolved.baseline)
            }
        }

  private def runChanged(shapeArgs: ShapeArgs, resolved: ResolvedPipeline)(using Frame): CliOutcome < Async =
    for
      selection <- ChangedFileSelector.select(resolved.repoRoot)
      outcome <- selection match
        case Result.Failure(outcome) => Sync.defer(outcome)
        case Result.Success(selected) =>
          if selected.files.isEmpty then Sync.defer(ChangedFileSelector.emptyOutcome)
          else
            EngineScanner
              .scanShape(
                shapeArgs
                  .copy(files = selected.files.map(file => selected.repoRoot.resolve(file).toString), changed = false),
                resolved.plan
              )
              .map(result => ScanPipeline.outcomeFor(result, shapeArgs.format, resolved.baseline))
    yield outcome

  private def withResolved(body: ResolvedPipeline => CliOutcome < Async)(using Frame): CliOutcome < Async =
    Sync
      .defer(
        ScanPipeline.resolve(java.nio.file.Paths.get("").toAbsolutePath.normalize())
      )
      .flatMap {
        case Result.Failure(error)    => Sync.defer(ScanPipeline.failureOutcome(error))
        case Result.Success(resolved) => body(resolved)
      }
end ShapeCommand
