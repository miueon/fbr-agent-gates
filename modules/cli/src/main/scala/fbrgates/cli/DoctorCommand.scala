package fbrgates.cli

import fbrgates.rules.RuleCorpus
import java.nio.file.{Files, Paths}

object DoctorCommand:

  def run(args: List[String]): CliOutcome =
    args match
      case Nil => diagnose()
      case _ => CliOutcome(ExitCodes.Usage, Nil, List("fbr-gates: doctor takes no arguments"))

  private def gateLine: String = s"gate     fbr-gates ${GateVersion.version}"

  private def jvmLine: String = s"jvm      ${System.getProperty("java.version")}"

  private def errorProneFlagsLine: String =
    s"error-prone flags ${ErrorProneChildLauncher.requiredFlagsDescription}"

  private def rulesLine(rulesDir: String, corpusHash: String): String =
    s"rules    $rulesDir (hash $corpusHash, ${RuleCorpus.activeRuleCount} active)"

  private def javaLintCacheLine: String =
    val cacheDir = Paths.get(System.getProperty("user.home"), ".cache", "fbr-lint-classpath")
    if Files.isDirectory(cacheDir) then
      val stream = Files.list(cacheDir)
      try
        val count = stream.filter(path => path.getFileName.toString.endsWith(".cp")).count()
        s"java-lint cache $cacheDir (present, $count entries)"
      finally stream.close()
    else s"java-lint cache $cacheDir (absent)"

  private def corpusMismatchDiagnostic(rulesDir: java.nio.file.Path, expectedHash: String): Option[String] =
    EmbeddedEngine.extractedCorpusHash(rulesDir) match
      case Some(actual) if actual == expectedHash => None
      case Some(actual) =>
        Some(
          s"fbr-gates: corpus mismatch: extracted rules at $rulesDir hash $actual != packaged corpus hash $expectedHash; engine unavailable",
        )
      case None =>
        Some(
          s"fbr-gates: corpus mismatch: extracted rules at $rulesDir are incomplete (missing expected corpus files); engine unavailable",
        )

  private def diagnose(): CliOutcome =
    val platform = Platform.current
    val overrideValue =
      Option(System.getenv(ShapeEngine.overrideEnvironmentVariable)).filter(_.trim.nonEmpty)
    overrideValue match
      case Some(path) =>
        val warning =
          s"fbr-gates: warning: ${ShapeEngine.overrideEnvironmentVariable}=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"
        EmbeddedEngine.ensureRules() match
          case Left(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic))
          case Right(rules) =>
            corpusMismatchDiagnostic(rules.rulesDir, RuleCorpus.hash) match
              case Some(diagnostic) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, diagnostic))
              case None =>
                CliOutcome(
                  ExitCodes.Clean,
                  List(
                    gateLine,
                    s"platform $platform",
                    s"engine   $path (ast-grep ${GateVersion.astGrepVersion}; ${ShapeEngine.overrideEnvironmentVariable} override; not verified against the pinned checksum)",
                    rulesLine(rules.rulesDir.toString, rules.corpusHash),
                    jvmLine,
                    errorProneFlagsLine,
                    javaLintCacheLine,
                  ),
                  List(warning),
                )
      case None =>
        if !Platform.isSupported(platform) then
          CliOutcome(ExitCodes.EngineUnavailable, Nil, List(Platform.unsupportedDiagnostic(platform)))
        else
          EmbeddedEngine.ensureEngine(platform) match
            case Left(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.diagnostic))
            case Right(extracted) =>
              corpusMismatchDiagnostic(extracted.rulesDir, RuleCorpus.hash) match
                case Some(diagnostic) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(diagnostic))
                case None =>
                  CliOutcome(
                    ExitCodes.Clean,
                    List(
                      gateLine,
                      s"platform $platform",
                      s"engine   ${extracted.enginePath} (ast-grep ${GateVersion.astGrepVersion}; sha256 ok)",
                      s"native   ${extracted.nativeSource}",
                      rulesLine(extracted.rulesDir.toString, extracted.corpusHash),
                      jvmLine,
                      errorProneFlagsLine,
                      javaLintCacheLine,
                    ),
                    Nil,
                  )
