package fbrgates.cli

import scala.collection.mutable.ListBuffer

final case class ShapeArgs(format: FormatOption, files: List[String], rules: Set[String])

object ShapeCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates shape [--format human|json] [--rules <id,...>] <files>...",
    )

  private def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def parseArgs(args: List[String]): Either[CliOutcome, ShapeArgs] =
    var format = FormatOption.Human
    val files = ListBuffer.empty[String]
    var rules = Set.empty[String]
    var isTerminated = false
    var remaining = args
    var failure: Option[CliOutcome] = None
    while remaining.nonEmpty && failure.isEmpty do
      val head = remaining.head
      remaining = remaining.tail
      if isTerminated then files += head
      else if head == "--" then isTerminated = true
      else if head == "--help" || head == "-h" then
        failure = Some(CliOutcome(ExitCodes.Clean, usageLines, Nil))
      else if head == "--format" then
        remaining match
          case value :: rest =>
            FormatOption.fromRender(value) match
              case Some(parsed) => format = parsed
              case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
            remaining = rest
          case Nil => failure = Some(usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        val value = head.substring("--format=".length)
        FormatOption.fromRender(value) match
          case Some(parsed) => format = parsed
          case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
      else if head == "--rules" || head == "--rule" then
        remaining match
          case value :: rest => rules = value.split(",").toSet; remaining = rest
          case Nil => failure = Some(usageOutcome(s"$head requires a value"))
      else if head.startsWith("--rules=") then
        rules = head.substring("--rules=".length).split(",").toSet
      else if head.startsWith("--rule=") then
        rules = head.substring("--rule=".length).split(",").toSet
      else if head.startsWith("-") && head != "-" then
        failure = Some(usageOutcome(s"unknown option $head"))
      else files += head
    failure match
      case Some(outcome) => Left(outcome)
      case None if files.isEmpty => Left(usageOutcome("shape requires at least one file"))
      case None => Right(ShapeArgs(format, files.toList, rules))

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
