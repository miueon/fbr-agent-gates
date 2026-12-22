package fbrgates.cli

enum FormatOption derives CanEqual:
  case Human, Json

  def render: String = this match
    case FormatOption.Human => "human"
    case FormatOption.Json  => "json"

object FormatOption:

  def fromRender(value: String): Option[FormatOption] =
    value.trim.toLowerCase match
      case "human" => Some(FormatOption.Human)
      case "json"  => Some(FormatOption.Json)
      case _       => None

object ReportRender:

  def human(finding: Finding): String =
    val base =
      s"${finding.file}:${finding.line}: ${finding.rule} (${finding.severity.render}, ${finding.engine.render})"
    val message = firstSentence(finding.message)
    if message.isEmpty then base else s"$base $message"

  def firstSentence(message: String): String =
    val flattened = message.replaceAll("\\s+", " ").trim
    val sentenceEnd = flattened.indexOf(". ")
    if sentenceEnd >= 0 then flattened.substring(0, sentenceEnd + 1) else flattened

  def json(finding: Finding): String =
    val fields = scala.collection.mutable.ListBuffer.empty[String]
    fields += s""""file":${quoted(finding.file)}"""
    fields += s""""line":${finding.line}"""
    fields += s""""rule":${quoted(finding.rule)}"""
    fields += s""""severity":${quoted(finding.severity.render)}"""
    fields += s""""engine":${quoted(finding.engine.render)}"""
    fields += s""""message":${quoted(finding.message)}"""
    finding.span.foreach { span =>
      fields += s""""span":{"startLine":${span.startLine},"startColumn":${span.startColumn},"endLine":${span.endLine},"endColumn":${span.endColumn}}"""
    }
    fields += s""""witness":${quoted(finding.witness)}"""
    fields.mkString("{", ",", "}")

  def quoted(value: String): String =
    val builder = new StringBuilder
    builder.append('"')
    value.foreach {
      case '"'  => builder.append("\\\"")
      case '\\' => builder.append("\\\\")
      case '\n' => builder.append("\\n")
      case '\r' => builder.append("\\r")
      case '\t' => builder.append("\\t")
      case '\b' => builder.append("\\b")
      case '\f' => builder.append("\\f")
      case other if other < ' ' =>
        builder.append('\\')
        builder.append('u')
        builder.append(f"${other.toInt}%04x")
      case other => builder.append(other)
    }
    builder.append('"')
    builder.toString
