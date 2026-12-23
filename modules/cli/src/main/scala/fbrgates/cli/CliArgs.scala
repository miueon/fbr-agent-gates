package fbrgates.cli

import fbrgates.rules.EngineId
import kyo.{Absent, Present, Result}

object CliArgs:

  def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def helpOutcome(usageLines: List[String]): CliOutcome =
    CliOutcome(ExitCodes.Clean, usageLines, Nil)

  val exitCodeLines: List[String] =
    List(
      "Exit codes:",
      "  0  clean: no error-severity findings (warnings may still be reported), or help/version/doctor success",
      "  1  error-severity findings or scan errors reported",
      "  2  usage or configuration error (unknown command, option, format, or engine)",
      "  3  engine unavailable (engine or cache failure, or incomplete semantic execution)"
    )

  def isHelpToken(token: String): Boolean =
    token == "--help" || token == "-h"

  def parseFormatValue(value: String): Result[CliOutcome, FormatOption] =
    FormatOption.fromRender(value) match
      case Present(parsed) => Result.succeed(parsed)
      case Absent          => Result.fail(usageOutcome(s"unknown format $value (expected human|json)"))

  def parseEngineValue(value: String): Result[CliOutcome, EngineId] =
    EngineId.fromRender(value) match
      case Present(parsed) => Result.succeed(parsed)
      case Absent => Result.fail(usageOutcome(s"unknown engine $value (expected ast-grep|java-lint|error-prone)"))

  def ruleIds(value: String): Set[String] =
    value.split(",").toSet
end CliArgs
