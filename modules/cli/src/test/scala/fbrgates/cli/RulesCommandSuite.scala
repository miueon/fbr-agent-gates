package fbrgates.cli

class RulesCommandSuite extends munit.FunSuite:

  test("rules list renders every ledger row plus a counts line and exits 0"):
    val outcome = TestRuntime.runAsync(RulesCommand.run(List("list")))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    assertEquals(outcome.stdout.size, 161)
    assertEquals(outcome.stdout.head, "NO_COLLECTORS_TO_LIST java-lint error live")
    assertEquals(outcome.stdout.last, "160 rows, 149 live, 11 retired")

  test("rules list --engine filters rows and the counts line sums correctly"):
    val astGrep = TestRuntime.runAsync(RulesCommand.run(List("list", "--engine", "ast-grep")))
    assertEquals(astGrep.exitCode, ExitCodes.Clean)
    assertEquals(astGrep.stdout.last, "47 rows, 39 live, 8 retired")
    assert(astGrep.stdout.dropRight(1).forall(_.contains(" ast-grep ")))
    val javaLint = TestRuntime.runAsync(RulesCommand.run(List("list", "--engine", "java-lint")))
    assertEquals(javaLint.exitCode, ExitCodes.Clean)
    assertEquals(javaLint.stdout.last, "103 rows, 100 live, 3 retired")
    val errorProne = TestRuntime.runAsync(RulesCommand.run(List("list", "--engine=error-prone")))
    assertEquals(errorProne.exitCode, ExitCodes.Clean)
    assertEquals(errorProne.stdout.last, "10 rows, 10 live, 0 retired")

  test("rules list rejects an unknown engine and unknown options with exit 2"):
    val badEngine = TestRuntime.runAsync(RulesCommand.run(List("list", "--engine", "bogus")))
    assertEquals(badEngine.exitCode, ExitCodes.Usage)
    assert(badEngine.stderr.head.contains("unknown engine bogus"))
    val badOption = TestRuntime.runAsync(RulesCommand.run(List("list", "--bogus")))
    assertEquals(badOption.exitCode, ExitCodes.Usage)
    assert(badOption.stderr.head.contains("--bogus"))

  test("rules test rejects unknown options with exit 2"):
    val outcome = TestRuntime.runAsync(RulesCommand.run(List("test", "--bogus")))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("--bogus"))
end RulesCommandSuite
