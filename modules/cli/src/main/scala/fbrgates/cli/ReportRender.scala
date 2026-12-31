package fbrgates.cli
import kyo.{Json, Maybe}

final case class SpanWire(startLine: Int, startColumn: Int, endLine: Int, endColumn: Int) derives kyo.Schema

final case class FindingWire(
    file: String,
    line: Int,
    rule: String,
    severity: String,
    engine: String,
    message: String,
    retained: Boolean,
    span: Maybe[SpanWire],
    witness: String
) derives kyo.Schema

enum FormatOption derives CanEqual:
  case Human, Json

  def render: String = this match
    case FormatOption.Human => "human"
    case FormatOption.Json  => "json"

object FormatOption:

  def fromRender(value: String): kyo.Maybe[FormatOption] =
    value.trim.toLowerCase match
      case "human" => kyo.Present(FormatOption.Human)
      case "json"  => kyo.Present(FormatOption.Json)
      case _       => kyo.Absent

object ReportRender:

  def human(finding: Finding, isRetained: Boolean = false): String =
    val base =
      s"${finding.file}:${finding.line}: ${finding.rule} (${finding.severity.render}, ${finding.engine.render})"
    val message = firstSentence(finding.message)
    val marked  = if isRetained then " [retained]" else ""
    if message.isEmpty then s"$base$marked" else s"$base $message$marked"

  def firstSentence(message: String): String =
    val flattened   = message.replaceAll("\\s+", " ").trim
    val sentenceEnd = flattened.indexOf(". ")
    if sentenceEnd >= 0 then flattened.substring(0, sentenceEnd + 1) else flattened

  def json(finding: Finding, isRetained: Boolean = false): String =
    Json.encode(
      FindingWire(
        file = finding.file,
        line = finding.line,
        rule = finding.rule,
        severity = finding.severity.render,
        engine = finding.engine.render,
        message = finding.message,
        retained = isRetained,
        span = finding.span.map(span => SpanWire(span.startLine, span.startColumn, span.endLine, span.endColumn)),
        witness = finding.witness
      )
    )
end ReportRender
