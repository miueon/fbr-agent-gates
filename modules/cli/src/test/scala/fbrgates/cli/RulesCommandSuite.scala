package fbrgates.cli

class RulesCommandSuite extends munit.FunSuite:

  test("rules list renders every ledger row plus a counts line and exits 0"):
    val outcome = RulesCommand.run(List("list"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    assertEquals(outcome.stdout.size, 117)
    assertEquals(outcome.stdout.head, "NO_COLLECTORS_TO_LIST java-lint error live")
    assertEquals(outcome.stdout.last, "116 rows, 112 live, 4 retired")

  test("rules list --engine filters rows and the counts line sums correctly"):
    val astGrep = RulesCommand.run(List("list", "--engine", "ast-grep"))
    assertEquals(astGrep.exitCode, ExitCodes.Clean)
    assertEquals(astGrep.stdout.last, "45 rows, 41 live, 4 retired")
    assert(astGrep.stdout.dropRight(1).forall(_.contains(" ast-grep ")))
    val javaLint = RulesCommand.run(List("list", "--engine", "java-lint"))
    assertEquals(javaLint.exitCode, ExitCodes.Clean)
    assertEquals(javaLint.stdout.last, "61 rows, 61 live, 0 retired")
    val errorProne = RulesCommand.run(List("list", "--engine=error-prone"))
    assertEquals(errorProne.exitCode, ExitCodes.Clean)
    assertEquals(errorProne.stdout.last, "10 rows, 10 live, 0 retired")

  test("rules list rejects an unknown engine and unknown options with exit 2"):
    val badEngine = RulesCommand.run(List("list", "--engine", "bogus"))
    assertEquals(badEngine.exitCode, ExitCodes.Usage)
    assert(badEngine.stderr.head.contains("unknown engine bogus"))
    val badOption = RulesCommand.run(List("list", "--bogus"))
    assertEquals(badOption.exitCode, ExitCodes.Usage)
    assert(badOption.stderr.head.contains("unknown option --bogus"))

  test("rules test rejects unknown options with exit 2"):
    val outcome = RulesCommand.run(List("test", "--bogus"))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("unknown option --bogus"))
