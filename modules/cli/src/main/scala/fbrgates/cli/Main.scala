package fbrgates.cli
import kyo.*

final case class CliEntrypointOptions()

object Main extends KyoCaseApp[CliEntrypointOptions]:
  override def hasHelp            = false
  override def ignoreUnrecognized = true

  run { (_, remaining) =>
    for
      outcome <- Cli.dispatch(remaining.all.toList)
      _       <- printOutcome(outcome)
      _       <- Sync.defer(java.lang.System.exit(outcome.exitCode))
    yield ()
  }

  private def printOutcome(outcome: CliOutcome)(using Frame): Unit < Sync =
    for
      _ <- outcome.stdout.foldLeft(Sync.defer(()))((acc, line) => acc.flatMap(_ => Console.printLine(line)))
      _ <- outcome.stderr.foldLeft(Sync.defer(()))((acc, line) => acc.flatMap(_ => Console.printLineErr(line)))
    yield ()
