package fbrgates.rules

import kyo.{Absent, Maybe, Present, Result}

enum LedgerStatus derives CanEqual:
  case Live, Retired

  def render: String = this match
    case LedgerStatus.Live    => "live"
    case LedgerStatus.Retired => "retired"

object LedgerStatus:

  def fromRender(value: String): Maybe[LedgerStatus] =
    value.trim.toLowerCase match
      case "live"    => Present(LedgerStatus.Live)
      case "retired" => Present(LedgerStatus.Retired)
      case _         => Absent

final case class LedgerRow(
    ruleId: String,
    engine: EngineId,
    severity: Severity,
    status: LedgerStatus,
    severities: Set[Severity] = Set.empty
):
  def allowedSeverities: Set[Severity] =
    if severities.isEmpty then Set(severity) else severities

object RuleLedger:

  val resourcePath: String = "rule-ledger.csv"

  def packagedRows(): Maybe[List[LedgerRow]] =
    RuleCorpus.readResource(resourcePath).flatMap { bytes =>
      parse(new String(bytes, java.nio.charset.StandardCharsets.UTF_8)).toMaybe
    }

  def parse(text: String): Result[String, List[LedgerRow]] =
    val lines = text.split("\\n").toList
    lines match
      case header :: _ if header.trim == "rule_id,engine,severity,status,owner_issue,notes" =>
        val rows                   = scala.collection.mutable.ListBuffer.empty[LedgerRow]
        var failure: Maybe[String] = Absent
        lines.tail.foreach { rawLine =>
          val line = rawLine.stripSuffix("\r")
          if line.nonEmpty && failure.isEmpty then
            splitRow(line) match
              case Present(fields) =>
                LedgerStatus.fromRender(fields(3)) match
                  case Present(parsed) =>
                    EngineId.fromRender(fields(1)) match
                      case Present(engine) =>
                        val severityParts    = fields(2).split("\\|").toList
                        val parsedSeverities = severityParts.map(Severity.fromRender)
                        severityParts.nonEmpty && parsedSeverities.forall(_.isDefined) match
                          case true =>
                            val severities = parsedSeverities.flatMap(_.toList)
                            rows += LedgerRow(fields(0), engine, severities.head, parsed, severities.toSet)
                          case false =>
                            failure =
                              Present(s"fbr-gates: rule-ledger row for ${fields(0)} has unknown severity ${fields(2)}")
                      case Absent =>
                        failure =
                          Present(s"fbr-gates: rule-ledger row for ${fields(0)} has unknown engine ${fields(1)}")
                  case Absent =>
                    failure = Present(s"fbr-gates: rule-ledger row for ${fields(0)} has unknown status ${fields(3)}")
              case Absent =>
                failure = Present(s"fbr-gates: malformed rule-ledger row: $line")
          end if
        }
        failure match
          case Present(message) => Result.fail(message)
          case Absent           => Result.succeed(rows.toList)
      case _ => Result.fail("fbr-gates: rule-ledger.csv header mismatch")
    end match
  end parse

  private def splitRow(line: String): Maybe[List[String]] =
    val fields   = scala.collection.mutable.ListBuffer.empty[String]
    val current  = new StringBuilder
    var inQuotes = false
    var index    = 0
    while index < line.length do
      val char = line.charAt(index)
      if inQuotes then
        if char == '"' then
          if index + 1 < line.length && line.charAt(index + 1) == '"' then
            current.append('"')
            index += 1
          else inQuotes = false
        else current.append(char)
      else if char == '"' then inQuotes = true
      else if char == ',' && fields.size < 5 then
        fields += current.toString
        current.clear()
      else current.append(char)
      index += 1
    if inQuotes then Absent
    else
      fields += current.toString
      if fields.size == 6 then Present(fields.toList) else Absent
  end splitRow

  def duplicateLiveDefects(rows: List[LedgerRow]): List[String] =
    rows
      .filter(_.status == LedgerStatus.Live)
      .groupBy(row => (row.ruleId, row.engine))
      .toList
      .collect {
        case ((ruleId, engine), group) if group.size > 1 =>
          s"fbr-gates: rule-ledger defect: duplicate live row for rule $ruleId in engine ${engine.render} (${group.size} live rows)"
      }

  def counts(rows: List[LedgerRow]): (Int, Int, Int) =
    val live    = rows.count(_.status == LedgerStatus.Live)
    val retired = rows.count(_.status == LedgerStatus.Retired)
    (rows.size, live, retired)

  def engineCounts(rows: List[LedgerRow], engine: EngineId): (Int, Int, Int) =
    counts(rows.filter(_.engine == engine))

  def validateRows(rows: List[LedgerRow]): List[String] =
    rows.flatMap { row =>
      if row.ruleId.isEmpty then Present(s"fbr-gates: rule-ledger row for ${row.ruleId} has an empty field")
      else Absent
    }
end RuleLedger
