package fbrgates.cli
import fbrgates.rules.RuleCorpus
import kyo.*

object DoctorCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates doctor",
      "Takes no arguments. Reports the gate version, platform, embedded ast-grep engine",
      "path and checksum status, extracted rule corpus location and hash, JVM version,",
      "the error-prone child JVM flags, and the Gradle classpath snapshot cache state.",
      "",
      "Exit 0 means every checked component is healthy; exit 3 names the failing",
      "component on stderr.",
      "",
      "Troubleshooting: to reset a damaged cache, delete the cache directory printed",
      "here and run doctor again; extraction re-verifies checksums before use.",
      "",
      "Example:",
      "  ./lint.sh doctor"
    )

  def run(args: List[String])(using Frame): CliOutcome < Sync = args match
    case "--help" :: _ | "-h" :: _ => Sync.defer(CliArgs.helpOutcome(usageLines))
    case Nil                       => diagnose
    case _ =>
      Sync.defer(CliOutcome(ExitCodes.Usage, Nil, List("fbr-gates: doctor takes no arguments")))

  private def gateLine: String = s"gate     fbr-gates ${GateVersion.version}"

  private def jvmLine(using Frame): String < Sync =
    System.property[String]("java.version").map(version => s"jvm      ${version.getOrElse("")}")

  private def errorProneFlagsLine: String =
    s"error-prone flags ${ErrorProneChildLauncher.requiredFlagsDescription}"

  private def rulesLine(rulesDir: String, corpusHash: String): String =
    s"rules    $rulesDir (hash $corpusHash, ${RuleCorpus.activeRuleCount} active)"

  private def classpathCacheLine(using Frame): String < Sync =
    for
      environmentHome <- System.env[String]("FBR_GATES_HOME")
      userHome        <- System.property[String]("user.home")
      cacheDir = EmbeddedEngine.cacheRoot(environmentHome, userHome.getOrElse("")) / "gradle-classpath"
      present <-
        Abort.run[FileSystemException](Path.runReadOnly(cacheDir.list)).map {
          case Result.Success(entries) => Present(entries.count(_.name.exists(_.endsWith(".snapshot"))))
          case Result.Failure(_)       => Absent
          case Result.Panic(t)         => throw t
        }
    yield present.fold(s"classpath $cacheDir (absent)")(count =>
      s"classpath $cacheDir (present, $count Gradle snapshots)"
    )

  private def corpusMismatchDiagnostic(rulesDir: Path, expectedHash: String)(using Frame): Maybe[String] < Sync =
    EmbeddedEngine.extractedCorpusHash(rulesDir).map { actual =>
      actual.fold {
        Present(
          s"fbr-gates: corpus mismatch: extracted rules at $rulesDir are incomplete (missing expected corpus files); engine unavailable"
        )
      } { current =>
        if current == expectedHash then Absent
        else
          Present(
            s"fbr-gates: corpus mismatch: extracted rules at $rulesDir hash $current != packaged corpus hash $expectedHash; engine unavailable"
          )
      }
    }

  private def diagnose(using Frame): CliOutcome < Sync =
    for
      platform     <- Platform.current
      overridePath <- System.env[String](ShapeEngine.overrideEnvironmentVariable).map(_.filter(_.trim.nonEmpty))
      outcome      <- overridePath.fold(diagnoseEmbedded(platform))(path => diagnoseOverride(platform, path))
    yield outcome

  private def diagnoseOverride(platform: String, path: String)(using Frame): CliOutcome < Sync =
    val warning =
      s"fbr-gates: warning: ${ShapeEngine.overrideEnvironmentVariable}=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"
    EmbeddedEngine.ensureRules().flatMap {
      case Result.Failure(error) =>
        Sync.defer(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic)))
      case Result.Success(rules) =>
        for
          mismatch  <- corpusMismatchDiagnostic(rules.rulesDir, RuleCorpus.hash)
          cacheLine <- classpathCacheLine
          jvm       <- jvmLine
        yield mismatch.fold {
          CliOutcome(
            ExitCodes.Clean,
            List(
              gateLine,
              s"platform $platform",
              s"engine   $path (ast-grep ${GateVersion.astGrepVersion}; ${ShapeEngine.overrideEnvironmentVariable} override; not verified against the pinned checksum)",
              rulesLine(rules.rulesDir.toString, rules.corpusHash),
              jvm,
              errorProneFlagsLine,
              cacheLine
            ),
            List(warning)
          )
        }(diagnostic => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, diagnostic)))
    }
  end diagnoseOverride

  private def diagnoseEmbedded(platform: String)(using Frame): CliOutcome < Sync =
    if !Platform.isSupported(platform) then
      Sync.defer(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(Platform.unsupportedDiagnostic(platform))))
    else
      EmbeddedEngine.ensureEngine(platform).flatMap {
        case Result.Failure(error) => Sync.defer(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.diagnostic)))
        case Result.Success(extracted) =>
          for
            mismatch  <- corpusMismatchDiagnostic(extracted.rulesDir, RuleCorpus.hash)
            cacheLine <- classpathCacheLine
            jvm       <- jvmLine
          yield mismatch.fold {
            CliOutcome(
              ExitCodes.Clean,
              List(
                gateLine,
                s"platform $platform",
                s"engine   ${extracted.enginePath} (ast-grep ${GateVersion.astGrepVersion}; sha256 ok)",
                s"native   ${extracted.nativeSource}",
                rulesLine(extracted.rulesDir.toString, extracted.corpusHash),
                jvm,
                errorProneFlagsLine,
                cacheLine
              ),
              Nil
            )
          }(diagnostic => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(diagnostic)))
      }
end DoctorCommand
