package fbrgates.cli

object AstGrepFinding:

  def parseLine(line: String, witness: String): Option[Finding] =
    MiniJson.parse(line).flatMap(root => toFinding(root, witness))

  private def toFinding(root: JsonValue, witness: String): Option[Finding] =
    val fileValue = root.get("file").flatMap(_.asString).filter(_.nonEmpty)
    val ruleValue = root.get("ruleId").flatMap(_.asString).filter(_.nonEmpty)
    (fileValue, ruleValue) match
      case (Some(rawFile), Some(rule)) =>
        val file = if rawFile.startsWith("./") then rawFile.substring(2) else rawFile
        val severity = root.get("severity").flatMap(_.asString).map(Severity.fromRender).getOrElse(Severity.Warning)
        val message = root
          .get("message")
          .flatMap(_.asString)
          .orElse(root.get("note").flatMap(_.asString))
          .getOrElse("")
          .trim
        val range = root.get("range")
        val start = range.flatMap(_.get("start"))
        val end = range.flatMap(_.get("end"))
        val startLineZero = start.flatMap(_.get("line")).flatMap(_.asLong).getOrElse(0L)
        val startColumnZero = start.flatMap(_.get("column")).flatMap(_.asLong).getOrElse(0L)
        val endLineZero = end.flatMap(_.get("line")).flatMap(_.asLong).getOrElse(startLineZero)
        val endColumnZero = end.flatMap(_.get("column")).flatMap(_.asLong).getOrElse(startColumnZero)
        val line = (startLineZero + 1).toInt
        val span = Some(
          SourceSpan(
            startLine = line,
            startColumn = (startColumnZero + 1).toInt,
            endLine = (endLineZero + 1).toInt,
            endColumn = (endColumnZero + 1).toInt,
          ),
        )
        Some(
          Finding(
            file = file,
            line = line,
            span = span,
            rule = rule,
            severity = severity,
            engine = EngineId.AstGrep,
            message = message,
            witness = witness,
          ),
        )
      case _ => None
