package fbrgates.cli

class CliSuite extends munit.FunSuite:

  test("version prints gate, engine and corpus identity and exits 0"):
    val outcome = Cli.run(List("version"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stdout, List("fbr-gates 0.1.0  ast-grep none  rules none  engine kyo"))
    assertEquals(outcome.stderr, Nil)

  test("--help exits 0 and lists the registry commands"):
    val outcome = Cli.run(List("--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("version"))
    assert(text.contains("shape"))
    assertEquals(outcome.stderr, Nil)

  test("an unknown option exits 2 with the diagnostic on stderr only"):
    val outcome = Cli.run(List("--bogus"))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assertEquals(outcome.stdout, Nil)
    assertEquals(outcome.stderr, List("fbr-gates: unknown option --bogus"))

  test("an unknown command exits 2"):
    val outcome = Cli.run(List("bogus"))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("unknown command bogus"))

  test("stub subcommands exit 3 naming their owning issue"):
    val expectations = List(
      ("shape", "010"),
      ("java-lint", "011"),
      ("error-prone", "012"),
      ("all", "013"),
      ("rules", "013"),
      ("doctor", "013"),
    )
    expectations.foreach { case (name, issue) =>
      val outcome = Cli.run(List(name))
      assertEquals(outcome.exitCode, ExitCodes.EngineUnavailable, s"$name exit code")
      assertEquals(outcome.stdout, Nil, s"$name stdout")
      assertEquals(
        outcome.stderr,
        List(s"fbr-gates: $name is not available in this build (issue $issue)"),
        s"$name diagnostic",
      )
    }
