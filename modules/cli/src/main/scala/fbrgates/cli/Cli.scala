package fbrgates.cli
import kyo.*

object Cli:

  def helpText: List[String] =
    val commandLines = Commands.registry.map { command =>
      val availability = command.owningIssue match
        case Present(issue) => s" (issue $issue)"
        case Absent         => ""
      s"  ${command.name}$availability  ${command.summary}"
    }
    List(
      s"fbr-gates ${GateVersion.version}",
      "Usage: fbr-gates COMMAND [options]",
      "Commands:"
    ) ++ commandLines ++ List(
      "",
      "Run <command> --help for the full guide to one command. Through the consumer",
      "bootstrap the same commands run as ./lint.sh <command> (or ./tools/lint.sh).",
      "",
      "Prerequisite: JDK 25 on PATH. The ast-grep engine and rule corpus ship with the",
      "release assets, are checksum-verified on first use, and need no other tool.",
      "",
      "Examples:",
      "  ./lint.sh shape <files>...",
      "  ./lint.sh shape --format json <files>...",
      "  ./lint.sh java-lint --module :backend:service <files>...",
      "  ./lint.sh error-prone --module :backend:service <files>...",
      "  ./lint.sh all <files>...",
      "  bash lint.sh all --changed",
      "  ./lint.sh rules list --engine java-lint",
      "  ./lint.sh doctor",
      "",
      "Shared options:",
      "  --format human|json       one finding per line (default), or one JSON object per line",
      "  --rules <id,...>          restrict to comma-separated rule ids (see rules list)",
      "  --module <gradle-module>  explicit Gradle module (java-lint, error-prone, all)",
      "  --changed                 select changed .java files from Git instead of naming files:",
      "                            staged + unstaged changes vs HEAD plus non-ignored untracked",
      "                            files; committed changes are excluded (HEAD baseline), and",
      "                            --changed cannot be combined with explicit file paths",
      "",
      "Findings carry a severity (error, warning, info, hint); only error-severity",
      "findings and scan errors fail the gate with exit 1.",
      ""
    ) ++ CliArgs.exitCodeLines ++ List(
      "",
      "Environment:",
      "  ./lint.sh bootstrap: FBR_GATES_HOME (install and cache root; default ~/.cache/fbr-gates),",
      "    FBR_GATES_RELEASE_DIR (use local release assets instead of downloading),",
      "    FBR_GATES_DOWNLOAD_BASE_URL (release asset base URL), FBR_GATES_OFFLINE=1 (never download).",
      "  Jar runtime: FBR_GATES_NATIVE_JAR selects the native engine jar explicitly.",
      "",
      "Cold and warm runs:",
      "  The first ./lint.sh run downloads, checksum-verifies and installs the pinned",
      "  release; the jar extracts and verifies its embedded engine on first use.",
      "  Later runs reuse the warm cache. With FBR_GATES_OFFLINE=1 the bootstrap uses",
      "  only the warm cache or FBR_GATES_RELEASE_DIR.",
      "",
      "Troubleshooting:",
      "  Run ./lint.sh doctor for platform, engine, corpus and cache health.",
      "  To reset a damaged cache, delete the cache directory doctor prints (or the",
      "  version directory under FBR_GATES_HOME) and run again; re-extraction",
      "  re-verifies checksums.",
      "  Missing or mismatched engine assets fail closed with exit 3; nothing falls",
      "  back to a PATH binary."
    )
  end helpText

  private def helpOutcome: CliOutcome =
    CliOutcome(ExitCodes.Clean, helpText, Nil)

  def run(args: List[String]): CliOutcome =
    import AllowUnsafe.embrace.danger
    KyoApp.Unsafe.runAndBlock(Duration.Infinity)(dispatch(args)) match
      case Result.Success(outcome) => outcome
      case Result.Failure(error)   => throw error
      case Result.Panic(error)     => throw error

  def dispatch(args: List[String])(using Frame): CliOutcome < Async = args match
    case Nil =>
      Sync.defer(helpOutcome)
    case "--help" :: _ | "-h" :: _ | "help" :: _ =>
      Sync.defer(helpOutcome)
    case "--version" :: _ =>
      Commands.version.handler(Nil)
    case head :: _ if head.startsWith("-") =>
      Sync.defer(CliArgs.usageOutcome(s"unknown option $head"))
    case head :: rest if head == ErrorProneChildLauncher.workerCommand =>
      ErrorProneWorker.run(rest)
    case head :: rest =>
      Commands
        .find(head)
        .fold(Sync.defer(CliArgs.usageOutcome(s"unknown command $head")))(command => command.handler(rest))
end Cli
