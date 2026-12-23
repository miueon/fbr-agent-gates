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
    ) ++ commandLines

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
      Sync.defer(ErrorProneWorker.run(rest))
    case head :: rest =>
      Commands
        .find(head)
        .fold(Sync.defer(CliArgs.usageOutcome(s"unknown command $head")))(command => command.handler(rest))
end Cli
