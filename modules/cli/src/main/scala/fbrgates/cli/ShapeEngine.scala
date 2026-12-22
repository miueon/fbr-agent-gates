package fbrgates.cli

import java.nio.file.{Files, Path, Paths}

final case class ShapeRun(
    findings: List[Finding],
    diagnostics: List[String],
    warningLines: List[String],
    isEngineFailed: Boolean,
)

object ShapeEngine:

  val overrideEnvironmentVariable: String = "FBR_GATES_AST_GREP"

  def overrideWarning(path: String): String =
    s"fbr-gates: warning: $overrideEnvironmentVariable=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"

  def run(files: List[String]): ShapeRun =
    val invocationDir = Paths.get("").toAbsolutePath.normalize()
    val repoRoot = RepoDiscovery.findRepoRoot(invocationDir)
    resolveChildArgs(files, invocationDir, repoRoot) match
      case Left(missing) =>
        ShapeRun(Nil, List(s"fbr-gates: shape file not found: $missing"), Nil, isEngineFailed = true)
      case Right(childArgs) =>
        val overridePath =
          Option(System.getenv(overrideEnvironmentVariable)).filter(_.trim.nonEmpty).map(_.trim)
        overridePath match
          case Some(path) =>
            val warning = overrideWarning(path)
            val enginePath = Paths.get(path)
            if !Files.isRegularFile(enginePath) then
              ShapeRun(
                Nil,
                List(s"fbr-gates: $overrideEnvironmentVariable override does not exist: $path"),
                List(warning),
                isEngineFailed = true,
              )
            else
              EmbeddedEngine.ensureRules() match
                case Left(error) => ShapeRun(Nil, List(error.diagnostic), List(warning), isEngineFailed = true)
                case Right(rules) =>
                  runEngine(enginePath, rules.configPath, repoRoot, childArgs, "ast-grep@FBR_GATES_AST_GREP-override", List(warning))
          case None =>
            val platform = Platform.current
            EmbeddedEngine.ensureEngine(platform) match
              case Left(error) => ShapeRun(Nil, List(error.diagnostic), Nil, isEngineFailed = true)
              case Right(extracted) =>
                runEngine(
                  extracted.enginePath,
                  extracted.configPath,
                  repoRoot,
                  childArgs,
                  s"ast-grep@${GateVersion.astGrepVersion}",
                  Nil,
                )

  private def runEngine(
      enginePath: Path,
      configPath: Path,
      repoRoot: Path,
      childArgs: List[String],
      witness: String,
      warningLines: List[String],
  ): ShapeRun =
    val run = AstGrepRunner.run(enginePath, configPath, repoRoot, childArgs, witness)
    if run.parseFailureCount > 0 then
      ShapeRun(
        Nil,
        List(s"fbr-gates: could not parse ast-grep JSON stream (${run.parseFailureCount} malformed line(s)); engine unavailable"),
        warningLines,
        isEngineFailed = true,
      )
    else if run.exitCode != 0 && !(run.exitCode == 1 && run.findings.exists(_.severity == Severity.Error)) then
      val stderrLines = run.stderr.trim.linesIterator.filter(_.nonEmpty).toList
      val diagnosticLines =
        if stderrLines.isEmpty then List("fbr-gates: ast-grep failed with no stderr output")
        else stderrLines
      ShapeRun(
        run.findings,
        List(s"fbr-gates: ast-grep exited ${run.exitCode} (engine failure); stderr follows") ++ diagnosticLines,
        warningLines,
        isEngineFailed = true,
      )
    else
      ShapeRun(run.findings, Nil, warningLines, isEngineFailed = false)

  private def resolveChildArgs(files: List[String], invocationDir: Path, repoRoot: Path): Either[String, List[String]] =
    val missing = files.find { file =>
      val resolved =
        if Paths.get(file).isAbsolute then Paths.get(file).normalize() else invocationDir.resolve(file).normalize()
      !Files.exists(resolved)
    }
    missing match
      case Some(file) => Left(file)
      case None =>
        Right(files.map { file =>
          val resolved =
            if Paths.get(file).isAbsolute then Paths.get(file).normalize() else invocationDir.resolve(file).normalize()
          RepoDiscovery.childPathArg(resolved, repoRoot)
        })
