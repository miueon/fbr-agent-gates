package fbrgates.cli

import fbrgates.rules.RuleCorpus

object DoctorCommand:

  def run(args: List[String]): CliOutcome =
    args match
      case Nil => diagnose()
      case _ => CliOutcome(ExitCodes.Usage, Nil, List("fbr-gates: doctor takes no arguments"))

  private def jvmLine: String = s"jvm      ${System.getProperty("java.version")}"

  private def errorProneFlagsLine: String =
    s"error-prone flags ${ErrorProneChildLauncher.requiredFlagsDescription}"

  private def rulesLine(rulesDir: String, corpusHash: String): String =
    s"rules    $rulesDir (hash $corpusHash, ${RuleCorpus.activeRuleCount} active)"

  private def diagnose(): CliOutcome =
    val platform = Platform.current
    val overrideValue = Option(System.getenv(ShapeCommand.overrideEnvironmentVariable)).filter(_.trim.nonEmpty)
    overrideValue match
      case Some(path) =>
        val warning = s"fbr-gates: warning: ${ShapeCommand.overrideEnvironmentVariable}=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"
        EmbeddedEngine.ensureRules() match
          case Left(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic))
          case Right(rules) =>
            CliOutcome(
              ExitCodes.Clean,
              List(
                s"platform $platform",
                s"engine   $path (FBR_GATES_AST_GREP override; not verified against the pinned checksum)",
                rulesLine(rules.rulesDir.toString, rules.corpusHash),
                jvmLine,
                errorProneFlagsLine,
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
              CliOutcome(
                ExitCodes.Clean,
                List(
                  s"platform $platform",
                  s"engine   ${extracted.enginePath} (sha256 ok)",
                  rulesLine(extracted.rulesDir.toString, extracted.corpusHash),
                  jvmLine,
                  errorProneFlagsLine,
                ),
                Nil,
              )
