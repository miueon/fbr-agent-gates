package fbrgates.cli

import fbrgates.rules.RuleCorpus

class CliSuite extends munit.FunSuite:

  test("version prints gate, engine and corpus identity and exits 0"):
    val outcome = Cli.run(List("version"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assert(RuleCorpus.hash.matches("[0-9a-f]{64}"))
    assertEquals(
      outcome.stdout,
      List(s"fbr-gates 0.1.0  ast-grep 0.45.3  rules ${RuleCorpus.hash}  engine kyo"),
    )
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

  test("unimplemented subcommands exit 3 naming their owning issue"):
    val expectations = List(
      ("java-lint", "011"),
      ("error-prone", "012"),
      ("all", "013"),
      ("rules", "013"),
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

  test("shape without files is a usage error"):
    val outcome = Cli.run(List("shape"))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assertEquals(outcome.stdout, Nil)
    assert(outcome.stderr.head.contains("shape requires at least one file"))
    val badFormat = Cli.run(List("shape", "--format", "xml", "SomeFile.java"))
    assertEquals(badFormat.exitCode, ExitCodes.Usage)
    assert(badFormat.stderr.head.contains("unknown format xml"))

  test("doctor fails closed when no embedded asset is on the classpath"):
    val outcome = Cli.run(List("doctor"))
    assertEquals(outcome.exitCode, ExitCodes.EngineUnavailable)
    assertEquals(outcome.stdout, Nil)
    assert(outcome.stderr.head.startsWith("fbr-gates:"))
