package fbrgates.cli

import fbrgates.rules.EngineId
import kyo.*

import java.nio.file.Paths

object PolicyCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates policy [--rules id,id] [--engine ast-grep|java-lint|error-prone]",
      "",
      "Resolves the repository-root .fbr-gates.json policy (if present) over packaged",
      "defaults and prints the effective per-rule plan. Missing file and empty object",
      "behave as packaged defaults; a present-but-invalid file fails with exit 2 naming",
      "the config file and offending key. --rules intersects with configured enablement.",
      "",
      "Examples:",
      "  ./lint.sh policy",
      "  ./lint.sh policy --engine ast-grep --rules no-boolean-flag-state",
      ""
    ) ++ CliArgs.exitCodeLines

  def run(args: List[String]): CliOutcome < Async =
    if args.exists(CliArgs.isHelpToken) then Sync.defer(CliArgs.helpOutcome(usageLines))
    else
      parseArgs(args) match
        case kyo.Result.Failure(outcome) => Sync.defer(outcome)
        case kyo.Result.Success((engineFilter, selected)) =>
          Sync.defer {
            val start = Paths.get("").toAbsolutePath.normalize()
            ProjectPolicy.resolve(start) match
              case kyo.Result.Failure(error) => CliOutcome(ExitCodes.Usage, Nil, List(error.render))
              case kyo.Result.Success(plan)  => render(plan, engineFilter, selected)
          }

  private def parseArgs(args: List[String]): kyo.Result[CliOutcome, (kyo.Maybe[EngineId], Set[String])] =
    var engine: kyo.Maybe[EngineId]    = Absent
    var selected: Set[String]          = Set.empty
    var rest                           = args
    var failure: kyo.Maybe[CliOutcome] = Absent
    while rest.nonEmpty && failure.isEmpty do
      rest.head match
        case "--engine" =>
          Maybe.fromOption(rest.drop(1).headOption) match
            case Present(value) =>
              CliArgs.parseEngineValue(value) match
                case kyo.Result.Success(parsed)  => engine = Present(parsed); rest = rest.drop(2)
                case kyo.Result.Failure(outcome) => failure = Present(outcome); rest = Nil
            case Absent => failure = Present(CliArgs.usageOutcome("--engine requires a value")); rest = Nil
        case value if value.startsWith("--engine=") =>
          CliArgs.parseEngineValue(value.substring("--engine=".length)) match
            case kyo.Result.Success(parsed)  => engine = Present(parsed); rest = rest.tail
            case kyo.Result.Failure(outcome) => failure = Present(outcome); rest = Nil
        case "--rules" =>
          Maybe.fromOption(rest.drop(1).headOption) match
            case Present(value) => selected = CliArgs.ruleIds(value); rest = rest.drop(2)
            case Absent         => failure = Present(CliArgs.usageOutcome("--rules requires a value")); rest = Nil
        case value if value.startsWith("--rules=") =>
          selected = CliArgs.ruleIds(value.substring("--rules=".length)); rest = rest.tail
        case other => failure = Present(CliArgs.usageOutcome(s"unknown option $other for policy")); rest = Nil
    end while
    failure match
      case Present(outcome) => kyo.Result.fail(outcome)
      case Absent           => kyo.Result.succeed((engine, selected))
  end parseArgs

  private def render(plan: ProjectPlan, engineFilter: kyo.Maybe[EngineId], selected: Set[String]): CliOutcome =
    val engines = engineFilter match
      case Present(engine) => List(engine)
      case Absent          => List(EngineId.AstGrep, EngineId.JavaLint, EngineId.ErrorProne)
    val effective = engines.flatMap { engine =>
      val ids = ProjectPolicy.intersectSelection(plan, engine, selected)
      plan.rules.toSeq.collect { case ((e, id), rule) if e == engine && ids.contains(id) => rule }.sortBy(_.ruleId)
    }
    val configLine = plan.configFile match
      case Present(file) => s"config $file"
      case Absent        => "config (none) packaged defaults"
    val ruleLines = effective.map { rule =>
      val inc = if rule.include.isEmpty then "-" else rule.include.mkString(";")
      val exc = if rule.exclude.isEmpty then "-" else rule.exclude.mkString(";")
      s"${rule.engine.render} ${rule.ruleId} enabled=${rule.isEnabled} severity=${rule.severity.render} include=$inc exclude=$exc"
    }
    CliOutcome(ExitCodes.Clean, configLine :: ruleLines, Nil)
end PolicyCommand
