package fbrgates.cli

import fbrgates.rules.EngineId
import kyo.{Absent, Present, Result}

object CliArgs:

  def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def helpOutcome(usageLines: List[String]): CliOutcome =
    CliOutcome(ExitCodes.Clean, usageLines, Nil)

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
