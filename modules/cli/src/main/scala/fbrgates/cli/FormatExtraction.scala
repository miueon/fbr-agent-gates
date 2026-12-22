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
            CliArgs.parseFormatValue(value) match
              case Left(outcome) => failure = Some(outcome)
              case Right(parsed) => format = parsed
            tail = rest
          case Nil => failure = Some(CliArgs.usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        CliArgs.parseFormatValue(CliArgs.inlineValue(head, "--format")) match
          case Left(outcome) => failure = Some(outcome)
          case Right(parsed) => format = parsed
      else remaining += head
    failure match
      case Some(outcome) => Left(outcome)
      case None => Right((format, remaining.toList))
