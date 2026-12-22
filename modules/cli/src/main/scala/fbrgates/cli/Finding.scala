package fbrgates.cli

enum Severity derives CanEqual:
  case Error, Warning, Info, Hint

  def render: String = this match
    case Severity.Error   => "error"
    case Severity.Warning => "warning"
    case Severity.Info    => "info"
    case Severity.Hint    => "hint"

object Severity:

  def fromRender(value: String): Severity =
    value.trim.toLowerCase match
      case "error"          => Severity.Error
      case "warning" | "warn" => Severity.Warning
      case "hint"           => Severity.Hint
      case _                => Severity.Info

final case class SourceSpan(startLine: Int, startColumn: Int, endLine: Int, endColumn: Int)

final case class Finding(
    file: String,
    line: Int,
    span: Option[SourceSpan],
    rule: String,
    severity: Severity,
    engine: String,
    message: String,
    witness: String,
)

object Finding:

  def render(finding: Finding): String =
    val spanText = finding.span match
      case Some(span) => s":${span.startLine}:${span.startColumn}-${span.endLine}:${span.endColumn}"
      case None       => ""
    s"${finding.file}:${finding.line}$spanText: ${finding.rule} (${finding.severity.render}) ${finding.message} [${finding.engine} ${finding.witness}]"

  def renderAll(findings: Seq[Finding]): List[String] = findings.map(render).toList

object ExitCodes:
  val Clean: Int = 0
  val FindingsAtError: Int = 1
  val Usage: Int = 2
  val EngineUnavailable: Int = 3

object FindingAggregation:

  def exitCode(findings: Seq[Finding], isEngineFailed: Boolean): Int =
    if isEngineFailed then ExitCodes.EngineUnavailable
    else if findings.exists(_.severity == Severity.Error) then ExitCodes.FindingsAtError
    else ExitCodes.Clean
