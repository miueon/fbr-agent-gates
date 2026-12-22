package fbrgates.cli

import scala.collection.mutable.ListBuffer

object FormatExtraction:

  def extract(args: List[String]): Either[CliOutcome, (FormatOption, List[String])] =
    val remaining = ListBuffer.empty[String]
    var format = FormatOption.Human
    var failure: Option[CliOutcome] = None
    var isTerminated = false
    var tail = args
    while tail.nonEmpty && failure.isEmpty do
      val head = tail.head
      tail = tail.tail
      if isTerminated then remaining += head
      else if head == "--" then isTerminated = true
      else if head == "--format" then
        tail match
          case value :: rest =>
            FormatOption.fromRender(value) match
              case Some(parsed) => format = parsed
              case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
            tail = rest
          case Nil => failure = Some(usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        val value = head.substring("--format=".length)
        FormatOption.fromRender(value) match
          case Some(parsed) => format = parsed
          case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
      else remaining += head
    failure match
      case Some(outcome) => Left(outcome)
      case None => Right((format, remaining.toList))

  private def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))
