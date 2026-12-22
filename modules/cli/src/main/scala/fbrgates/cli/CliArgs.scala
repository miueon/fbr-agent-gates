package fbrgates.cli

import scala.collection.mutable.ListBuffer

object CliArgs:

  final case class ScannedArgs(
      format: FormatOption,
      files: List[String],
      rules: Option[Set[String]],
      module: Option[String]
  )

  def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def helpOutcome(usageLines: List[String]): CliOutcome =
    CliOutcome(ExitCodes.Clean, usageLines, Nil)

  def isHelpToken(token: String): Boolean =
    token == "--help" || token == "-h"

  def parseFormatValue(value: String): Either[CliOutcome, FormatOption] =
    FormatOption.fromRender(value) match
      case Some(parsed) => Right(parsed)
      case None         => Left(usageOutcome(s"unknown format $value (expected human|json)"))

  def parseEngineValue(value: String): Either[CliOutcome, String] =
    EngineId.fromRender(value) match
      case Some(parsed) => Right(parsed.render)
      case None         => Left(usageOutcome(s"unknown engine $value (expected ast-grep|java-lint|error-prone)"))

  def inlineValue(token: String, option: String): String =
    token.substring(option.length + 1)

  def ruleIds(value: String): Set[String] =
    value.split(",").toSet

  def scan(
      args: List[String],
      usageLines: List[String],
      missingFilesMessage: String,
      allowsModule: Boolean
  ): Either[CliOutcome, ScannedArgs] =
    var format                      = FormatOption.Human
    val files                       = ListBuffer.empty[String]
    var rules: Option[Set[String]]  = None
    var module: Option[String]      = None
    var isTerminated                = false
    var remaining                   = args
    var failure: Option[CliOutcome] = None
    while remaining.nonEmpty && failure.isEmpty do
      val head = remaining.head
      remaining = remaining.tail
      if isTerminated then files += head
      else if head == "--" then isTerminated = true
      else if isHelpToken(head) then failure = Some(helpOutcome(usageLines))
      else if head == "--format" then
        remaining match
          case value :: rest =>
            parseFormatValue(value) match
              case Left(outcome) => failure = Some(outcome)
              case Right(parsed) => format = parsed
            remaining = rest
          case Nil => failure = Some(usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        parseFormatValue(inlineValue(head, "--format")) match
          case Left(outcome) => failure = Some(outcome)
          case Right(parsed) => format = parsed
      else if head == "--rules" || head == "--rule" then
        remaining match
          case value :: rest =>
            rules = Some(ruleIds(value))
            remaining = rest
          case Nil => failure = Some(usageOutcome(s"$head requires a value"))
      else if head.startsWith("--rules=") then rules = Some(ruleIds(inlineValue(head, "--rules")))
      else if head.startsWith("--rule=") then rules = Some(ruleIds(inlineValue(head, "--rule")))
      else if allowsModule && head == "--module" then
        remaining match
          case value :: rest =>
            module = Some(value)
            remaining = rest
          case Nil => failure = Some(usageOutcome("--module requires a value"))
      else if allowsModule && head.startsWith("--module=") then module = Some(inlineValue(head, "--module"))
      else if head.startsWith("-") && head != "-" then failure = Some(usageOutcome(s"unknown option $head"))
      else files += head
      end if
    end while
    failure match
      case Some(outcome)         => Left(outcome)
      case None if files.isEmpty => Left(usageOutcome(missingFilesMessage))
      case None                  => Right(ScannedArgs(format, files.toList, rules, module))
  end scan
end CliArgs
