package fbrgates.cli

import fbrgates.rules.RuleLedger
import java.nio.file.{Path, Paths}
import scala.collection.mutable.ListBuffer

final case class AllArgs(
    format: FormatOption,
    files: List[String],
    rules: Option[Set[String]],
    module: Option[String],
)

object AllCommand:

  val engineOrder: List[EngineId] = List(EngineId.AstGrep, EngineId.JavaLint, EngineId.ErrorProne)

  val traceEnvironmentVariable: String = "FBR_GATES_TRACE_ENGINES"

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates all [--format human|json] [--rules <id,...>] [--module <gradle-module>] <files>...",
    )

  private def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def parseArgs(args: List[String]): Either[CliOutcome, AllArgs] =
    var format = FormatOption.Human
    val files = ListBuffer.empty[String]
    var rules: Option[Set[String]] = None
    var module: Option[String] = None
    var isTerminated = false
    var remaining = args
    var failure: Option[CliOutcome] = None
    while remaining.nonEmpty && failure.isEmpty do
      val head = remaining.head
      remaining = remaining.tail
      if isTerminated then files += head
      else if head == "--" then isTerminated = true
      else if head == "--help" || head == "-h" then
        failure = Some(CliOutcome(ExitCodes.Clean, usageLines, Nil))
      else if head == "--format" then
        remaining match
          case value :: rest =>
            FormatOption.fromRender(value) match
              case Some(parsed) => format = parsed
              case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
            remaining = rest
          case Nil => failure = Some(usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        val value = head.substring("--format=".length)
        FormatOption.fromRender(value) match
          case Some(parsed) => format = parsed
          case None => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
      else if head == "--rules" || head == "--rule" then
        remaining match
          case value :: rest => rules = Some(value.split(",").toSet); remaining = rest
          case Nil => failure = Some(usageOutcome(s"$head requires a value"))
      else if head.startsWith("--rules=") then
        rules = Some(head.substring("--rules=".length).split(",").toSet)
      else if head.startsWith("--rule=") then
        rules = Some(head.substring("--rule=".length).split(",").toSet)
      else if head == "--module" then
        remaining match
          case value :: rest => module = Some(value); remaining = rest
          case Nil => failure = Some(usageOutcome("--module requires a value"))
      else if head.startsWith("--module=") then
        module = Some(head.substring("--module=".length))
      else if head.startsWith("-") && head != "-" then
        failure = Some(usageOutcome(s"unknown option $head"))
      else files += head
    failure match
      case Some(outcome) => Left(outcome)
      case None if files.isEmpty => Left(usageOutcome("all requires at least one file"))
      case None => Right(AllArgs(format, files.toList, rules, module))

  def run(args: List[String]): CliOutcome =
    parseArgs(args) match
      case Left(outcome) => outcome
      case Right(allArgs) => execute(allArgs)

  private def traceLines: List[String] =
    Option(System.getenv(traceEnvironmentVariable)).filter(_.trim.nonEmpty) match
      case Some(_) => engineOrder.map(engine => s"fbr-gates trace: engine-run ${engine.render}")
      case None    => Nil

  private def ledgerDefectOutcome: Option[CliOutcome] =
    RuleLedger.packagedRows() match
      case None =>
        Some(
          CliOutcome(
            ExitCodes.EngineUnavailable,
            Nil,
            List(s"fbr-gates: packaged rule ledger resource ${RuleLedger.resourcePath} is missing; engine unavailable"),
          ),
        )
      case Some(rows) =>
        val defects = RuleLedger.validateRows(rows) ++ RuleLedger.duplicateLiveDefects(rows)
        if defects.isEmpty then None
        else Some(CliOutcome(ExitCodes.Usage, Nil, defects))

  private def relativizeFindingPath(finding: Finding, invocationDir: Path, repoRoot: Path): Finding =
    if invocationDir == repoRoot then finding
    else
      val raw = Paths.get(finding.file)
      val absolute = if raw.isAbsolute then raw.normalize() else invocationDir.resolve(raw).normalize()
      if absolute.startsWith(repoRoot) then
        finding.copy(file = repoRoot.relativize(absolute).toString.replace('\\', '/'))
      else finding

  private def execute(allArgs: AllArgs): CliOutcome =
    ledgerDefectOutcome match
      case Some(outcome) => outcome
      case None =>
        val invocationDir = Paths.get("").toAbsolutePath.normalize()
        val repoRoot = RepoDiscovery.findRepoRoot(invocationDir)
        val moduleRulesTail =
          allArgs.module.map(module => List("--module", module)).getOrElse(Nil) ++
            allArgs.rules.map(rules => List("--rules", rules.toList.sorted.mkString(","))).getOrElse(Nil)
        val shapeArgs = ShapeArgs(allArgs.format, allArgs.files, allArgs.rules.getOrElse(Set.empty))
        val shapeResult = EngineScanner.scanShape(shapeArgs)
        val javaLintResult = EngineScanner.scanJavaLint(moduleRulesTail ++ allArgs.files)
        val errorProneResult = EngineScanner.scanErrorProne(moduleRulesTail ++ allArgs.files)
        val results = List(shapeResult, javaLintResult, errorProneResult)
        val mergedRaw = results.flatMap(_.findings)
        val merged = FindingPipeline.sort(
          FindingPipeline.dedupe(mergedRaw.map(finding => relativizeFindingPath(finding, invocationDir, repoRoot))),
        )
        val rendered =
          merged.map(finding =>
            if allArgs.format == FormatOption.Json then ReportRender.json(finding)
            else ReportRender.human(finding)
          )
        val summary =
          if allArgs.format == FormatOption.Json then Nil
          else List(if merged.size == 1 then "1 finding" else s"${merged.size} findings")
        CliOutcome(
          ExitPrecedence.worst(results.map(_.exitContribution)),
          rendered ++ summary,
          traceLines ++ results.flatMap(_.diagnostics),
        )

