package fbrgates.cli

object Main:

  def main(args: Array[String]): Unit =
    val outcome = Cli.run(args.toList)
    outcome.stdout.foreach(text => System.out.println(text))
    outcome.stderr.foreach(text => System.err.println(text))
    System.exit(outcome.exitCode)
