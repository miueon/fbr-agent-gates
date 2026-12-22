package fbrgates.cli

object Cli:

  def helpText: List[String] =
    val commandLines = Commands.registry.map { command =>
      val availability = command.owningIssue match
        case Some(issue) => s" (issue $issue)"
        case None        => ""
      s"  ${command.name}$availability  ${command.summary}"
    }
    List(
      s"fbr-gates ${GateVersion.version}",
      "Usage: fbr-gates COMMAND [options]",
      "Commands:",
    ) ++ commandLines

  private def helpOutcome: CliOutcome =
    CliOutcome(ExitCodes.Clean, helpText, Nil)

  private def usageOutcome(message: String): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(s"fbr-gates: $message"))

  def run(args: List[String]): CliOutcome = args match
    case Nil =>
      helpOutcome
    case "--help" :: _ | "-h" :: _ | "help" :: _ =>
      helpOutcome
    case "--version" :: _ =>
      Commands.version.handler(Nil)
    case head :: _ if head.startsWith("-") =>
      usageOutcome(s"unknown option $head")
    case head :: rest if head == ErrorProneChildLauncher.workerCommand =>
      ErrorProneWorker.run(rest)
    case head :: rest =>
      Commands.find(head) match
        case Some(command) => command.handler(rest)
        case None          => usageOutcome(s"unknown command $head")
