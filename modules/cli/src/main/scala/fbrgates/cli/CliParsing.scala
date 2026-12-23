package fbrgates.cli
import caseapp.core.parser.Parser
import kyo.*

object CliParsing:

  def parse[T](args: List[String], parser: Parser[T]): Result[CliOutcome, (T, List[String])] =
    parser
      .parse(args)
      .fold(
        error => Result.fail(CliArgs.usageOutcome(error.message)),
        pair => Result.succeed((pair._1, pair._2.toList))
      )

  def containsHelpToken(args: List[String]): Boolean =
    args.takeWhile(_ != "--").exists(CliArgs.isHelpToken)

  final case class FormatOptions(format: String = "human")

  def parseFormat(args: List[String]): Result[CliOutcome, (FormatOption, List[String])] =
    parse(args, Parser[FormatOptions].ignoreUnrecognized).flatMap { (options, remaining) =>
      CliArgs.parseFormatValue(options.format).map(format => (format, remaining))
    }
