package fbrgates.cli
import kyo.Maybe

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
      case "error"            => Severity.Error
      case "warning" | "warn" => Severity.Warning
      case "hint"             => Severity.Hint
      case _                  => Severity.Info

final case class SourceSpan(startLine: Int, startColumn: Int, endLine: Int, endColumn: Int)

final case class Finding(
    file: String,
    line: Int,
    span: Maybe[SourceSpan],
    rule: String,
    severity: Severity,
    engine: EngineId,
    message: String,
    witness: String
)

object Finding:

  def sortKey(finding: Finding): (String, Int, String, String, String) =
    (
      finding.file,
      finding.line,
      finding.rule,
      finding.engine.render,
      finding.witness
    )

object ExitCodes:
  val Clean: Int             = 0
  val FindingsAtError: Int   = 1
  val Usage: Int             = 2
  val EngineUnavailable: Int = 3

object FindingAggregation:

  def exitCode(findings: Seq[Finding], isEngineFailed: Boolean): Int =
    if isEngineFailed then ExitCodes.EngineUnavailable
    else if findings.exists(_.severity == Severity.Error) then ExitCodes.FindingsAtError
    else ExitCodes.Clean

  def exitCode(exitFloor: Int, findings: Seq[Finding], isEngineFailed: Boolean): Int =
    if isEngineFailed then ExitCodes.EngineUnavailable
    else if exitFloor == ExitCodes.Usage then ExitCodes.Usage
    else if exitFloor == ExitCodes.FindingsAtError || findings.exists(_.severity == Severity.Error) then
      ExitCodes.FindingsAtError
    else ExitCodes.Clean

object ExitPrecedence:

  /** Total order over exit codes, strongest first: 3 engine unavailable dominates everything, 2 usage/configuration
    * next, 1 error findings next, 0 clean weakest. `worst` computes the maximum under this order and is the only
    * aggregation used by `all`.
    */
  def worst(codes: Iterable[Int]): Int =
    codes.maxBy(code =>
      code match
        case ExitCodes.EngineUnavailable => 3
        case ExitCodes.Usage             => 2
        case ExitCodes.FindingsAtError   => 1
        case _                           => 0
    )

object FindingPipeline:

  def dedupe(findings: Seq[Finding]): List[Finding] =
    findings.distinct.toList

  def sort(findings: Seq[Finding]): List[Finding] =
    findings.sortBy(Finding.sortKey).toList
