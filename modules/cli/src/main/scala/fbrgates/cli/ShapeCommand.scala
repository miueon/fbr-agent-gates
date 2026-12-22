package fbrgates.cli

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ListBuffer

final case class ShapeArgs(format: String, files: List[String])

object ShapeCommand:

  val overrideEnvironmentVariable: String = "FBR_GATES_AST_GREP"

  def usageLines: List[String] =
    List("Usage: fbr-gates shape [--format human|json] <files>...")

  private def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def parseArgs(args: List[String]): Either[CliOutcome, ShapeArgs] =
    var format = "human"
    val files = ListBuffer.empty[String]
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
          case value :: rest if value == "human" || value == "json" =>
            format = value
            remaining = rest
          case value :: _ => failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
          case Nil => failure = Some(usageOutcome("--format requires a value (human|json)"))
      else if head.startsWith("--format=") then
        val value = head.substring("--format=".length)
        if value == "human" || value == "json" then format = value
        else failure = Some(usageOutcome(s"unknown format $value (expected human|json)"))
      else if head.startsWith("-") && head != "-" then
        failure = Some(usageOutcome(s"unknown option $head"))
      else files += head
    failure match
      case Some(outcome) => Left(outcome)
      case None if files.isEmpty => Left(usageOutcome("shape requires at least one file"))
      case None => Right(ShapeArgs(format, files.toList))

  def run(args: List[String]): CliOutcome =
    parseArgs(args) match
      case Left(outcome) => outcome
      case Right(shapeArgs) => execute(shapeArgs)

  private def overridePath: Option[String] =
    Option(System.getenv(overrideEnvironmentVariable)).filter(_.trim.nonEmpty).map(_.trim)

  private def overrideWarning(path: String): String =
    s"fbr-gates: warning: $overrideEnvironmentVariable=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"

  private def execute(shapeArgs: ShapeArgs): CliOutcome =
    val invocationDir = Paths.get("").toAbsolutePath.normalize()
    val repoRoot = RepoDiscovery.findRepoRoot(invocationDir)
    resolveChildArgs(shapeArgs.files, invocationDir, repoRoot) match
      case Left(outcome) => outcome
      case Right(childArgs) =>
        overridePath match
          case Some(path) => executeWithOverride(shapeArgs, childArgs, repoRoot, path)
          case None => executeWithEmbedded(shapeArgs, childArgs, repoRoot)

  private def executeWithEmbedded(shapeArgs: ShapeArgs, childArgs: List[String], repoRoot: Path): CliOutcome =
    val platform = Platform.current
    EmbeddedEngine.ensureEngine(platform) match
      case Left(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.diagnostic))
      case Right(extracted) =>
        runEngine(
          shapeArgs = shapeArgs,
          childArgs = childArgs,
          repoRoot = repoRoot,
          enginePath = extracted.enginePath,
          configPath = extracted.configPath,
          witness = s"ast-grep@${GateVersion.astGrepVersion}",
          warningLines = Nil,
        )

  private def executeWithOverride(shapeArgs: ShapeArgs, childArgs: List[String], repoRoot: Path, path: String): CliOutcome =
    val warning = overrideWarning(path)
    val enginePath = Paths.get(path)
    if !Files.isRegularFile(enginePath) then
      CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, s"fbr-gates: $overrideEnvironmentVariable override does not exist: $path"))
    else
      EmbeddedEngine.ensureRules() match
        case Left(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic))
        case Right(rules) =>
          runEngine(
            shapeArgs = shapeArgs,
            childArgs = childArgs,
            repoRoot = repoRoot,
            enginePath = enginePath,
            configPath = rules.configPath,
            witness = "ast-grep@FBR_GATES_AST_GREP-override",
            warningLines = List(warning),
          )

  private def runEngine(
      shapeArgs: ShapeArgs,
      childArgs: List[String],
      repoRoot: Path,
      enginePath: Path,
      configPath: Path,
      witness: String,
      warningLines: List[String],
  ): CliOutcome =
    val run = AstGrepRunner.run(enginePath, configPath, repoRoot, childArgs, witness)
    if run.parseFailureCount > 0 then
      CliOutcome(
        ExitCodes.EngineUnavailable,
        Nil,
        warningLines ++ List(s"fbr-gates: could not parse ast-grep JSON stream (${run.parseFailureCount} malformed line(s)); engine unavailable"),
      )
    else if run.exitCode != 0 && !(run.exitCode == 1 && run.findings.exists(_.severity == Severity.Error)) then
      val stderrLines = run.stderr.trim.linesIterator.filter(_.nonEmpty).toList
      val diagnosticLines =
        if stderrLines.isEmpty then List("fbr-gates: ast-grep failed with no stderr output")
        else stderrLines
      CliOutcome(
        ExitCodes.EngineUnavailable,
        Nil,
        warningLines ++ List(s"fbr-gates: ast-grep exited ${run.exitCode} (engine failure); stderr follows") ++ diagnosticLines,
      )
    else
      val stdoutLines =
        if shapeArgs.format == "json" then run.findings.map(ReportRender.json)
        else run.findings.map(ReportRender.human)
      CliOutcome(
        FindingAggregation.exitCode(run.findings, isEngineFailed = false),
        stdoutLines,
        warningLines,
      )

  private def resolveChildArgs(files: List[String], invocationDir: Path, repoRoot: Path): Either[CliOutcome, List[String]] =
    val missing = files.find { file =>
      val resolved = if Paths.get(file).isAbsolute then Paths.get(file).normalize() else invocationDir.resolve(file).normalize()
      !Files.exists(resolved)
    }
    missing match
      case Some(file) => Left(usageOutcome(s"shape file not found: $file"))
      case None =>
        Right(files.map { file =>
          val resolved = if Paths.get(file).isAbsolute then Paths.get(file).normalize() else invocationDir.resolve(file).normalize()
          RepoDiscovery.childPathArg(resolved, repoRoot)
        })