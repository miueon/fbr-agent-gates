package fbrgates.rules

enum LedgerStatus derives CanEqual:
  case Live, Retired

  def render: String = this match
    case LedgerStatus.Live    => "live"
    case LedgerStatus.Retired => "retired"

object LedgerStatus:

  def fromRender(value: String): Option[LedgerStatus] =
    value.trim.toLowerCase match
      case "live"    => Some(LedgerStatus.Live)
      case "retired" => Some(LedgerStatus.Retired)
      case _         => None

final case class LedgerRow(
    ruleId: String,
    engine: String,
    severity: String,
    status: LedgerStatus,
)

object RuleLedger:

  val resourcePath: String = "rule-ledger.csv"

  val knownEngines: List[String] = List("ast-grep", "java-lint", "error-prone")

  def packagedRows(): Option[List[LedgerRow]] =
    RuleCorpus.readResource(resourcePath).flatMap { bytes =>
      parse(new String(bytes, java.nio.charset.StandardCharsets.UTF_8)).toOption
    }

  def parse(text: String): Either[String, List[LedgerRow]] =
    val lines = text.split("\\n").toList
    lines.headOption match
      case Some(header) if header.trim == "rule_id,engine,severity,status,owner_issue,notes" =>
        val rows = scala.collection.mutable.ListBuffer.empty[LedgerRow]
        var failure: Option[String] = None
        lines.tail.foreach { rawLine =>
          val line = rawLine.stripSuffix("\r")
          if line.nonEmpty && failure.isEmpty then
            splitRow(line) match
              case Some(fields) =>
                val status = LedgerStatus.fromRender(fields(3))
                status match
                  case Some(parsed) =>
                    rows += LedgerRow(fields(0), fields(1), fields(2), parsed)
                  case None =>
                    failure = Some(s"fbr-gates: rule-ledger row for ${fields(0)} has unknown status ${fields(3)}")
              case None =>
                failure = Some(s"fbr-gates: malformed rule-ledger row: $line")
        }
        failure match
          case Some(message) => Left(message)
          case None          => Right(rows.toList)
      case _ => Left("fbr-gates: rule-ledger.csv header mismatch")

  private def splitRow(line: String): Option[List[String]] =
    val fields = scala.collection.mutable.ListBuffer.empty[String]
    val current = new StringBuilder
    var inQuotes = false
    var index = 0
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
    if inQuotes then None
    else
      fields += current.toString
      if fields.size == 6 then Some(fields.toList) else None

  def duplicateLiveDefects(rows: List[LedgerRow]): List[String] =
    rows
      .filter(_.status == LedgerStatus.Live)
      .groupBy(row => (row.ruleId, row.engine))
      .toList
      .collect { case ((ruleId, engine), group) if group.size > 1 =>
        s"fbr-gates: rule-ledger defect: duplicate live row for rule $ruleId in engine $engine (${group.size} live rows)"
      }

  def counts(rows: List[LedgerRow]): (Int, Int, Int) =
    val live = rows.count(_.status == LedgerStatus.Live)
    val retired = rows.count(_.status == LedgerStatus.Retired)
    (rows.size, live, retired)

  def engineCounts(rows: List[LedgerRow], engine: String): (Int, Int, Int) =
    counts(rows.filter(_.engine == engine))

  def validateRows(rows: List[LedgerRow]): List[String] =
    rows.flatMap { row =>
      if !knownEngines.contains(row.engine) then
        Some(s"fbr-gates: rule-ledger row for ${row.ruleId} names unknown engine ${row.engine}")
      else if row.ruleId.isEmpty || row.severity.isEmpty then
        Some(s"fbr-gates: rule-ledger row for ${row.ruleId} has an empty field")
      else None
    }
