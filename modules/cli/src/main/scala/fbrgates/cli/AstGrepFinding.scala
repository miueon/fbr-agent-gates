package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Json, Maybe, Present}

final case class AstGrepPosWire(line: Double, column: Double) derives kyo.Schema

final case class AstGrepRangeWire(start: Maybe[AstGrepPosWire], end: Maybe[AstGrepPosWire]) derives kyo.Schema

final case class AstGrepWire(
    file: String,
    ruleId: String,
    severity: Maybe[String],
    message: Maybe[String],
    note: Maybe[String],
    range: Maybe[AstGrepRangeWire]
) derives kyo.Schema

object AstGrepFinding:

  def parseLine(line: String, witness: String): Maybe[Finding] =
    Json.decode[AstGrepWire](line, maxDepth = 16).toMaybe.flatMap(wire => toFinding(wire, witness))

  private def toFinding(wire: AstGrepWire, witness: String): Maybe[Finding] =
    if wire.file.isEmpty || wire.ruleId.isEmpty then Absent
    else
      val file     = if wire.file.startsWith("./") then wire.file.substring(2) else wire.file
      val severity = wire.severity.map(s => Severity.fromRender(s).getOrElse(Severity.Info)).getOrElse(Severity.Warning)
      val message  = wire.message.orElse(wire.note).getOrElse("").trim
      val startLineZero   = wire.range.flatMap(_.start).map(_.line.toLong).getOrElse(0L)
      val startColumnZero = wire.range.flatMap(_.start).map(_.column.toLong).getOrElse(0L)
      val endLineZero     = wire.range.flatMap(_.end).map(_.line.toLong).getOrElse(startLineZero)
      val endColumnZero   = wire.range.flatMap(_.end).map(_.column.toLong).getOrElse(startColumnZero)
      val line            = (startLineZero + 1).toInt
      Present(
        Finding(
          file = file,
          line = line,
          span = Present(
            SourceSpan(
              startLine = line,
              startColumn = (startColumnZero + 1).toInt,
              endLine = (endLineZero + 1).toInt,
              endColumn = (endColumnZero + 1).toInt
            )
          ),
          rule = wire.ruleId,
          severity = severity,
          engine = EngineId.AstGrep,
          message = message,
          witness = witness
        )
      )
end AstGrepFinding
