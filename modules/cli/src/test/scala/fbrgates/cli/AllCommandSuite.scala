package fbrgates.cli
import fbrgates.rules.{EngineId, LedgerStatus, RuleLedger}
import kyo.{Absent, Present, Result}

class AllCommandSuite extends munit.FunSuite:

  test("all runs the engines in the declared deterministic order"):
    assertEquals(
      AllCommand.engineOrder,
      List(EngineId.AstGrep, EngineId.JavaLint, EngineId.ErrorProne)
    )

  test("all without files is a usage error naming the requirement"):
    val outcome = TestRuntime.runAsync(AllCommand.run(Nil))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("all requires at least one file"))

  test("all rejects unknown options and bad formats with exit 2"):
    val unknown = TestRuntime.runAsync(AllCommand.run(List("--bogus", "A.java")))
    assertEquals(unknown.exitCode, ExitCodes.Usage)
    assert(unknown.stderr.head.contains("--bogus"))
    val badFormat = TestRuntime.runAsync(AllCommand.run(List("--format", "xml", "A.java")))
    assertEquals(badFormat.exitCode, ExitCodes.Usage)
    assert(badFormat.stderr.head.contains("unknown format xml"))

  test("all --rules takes comma-separated ids and --module a single value"):
    AllCommand.parseArgs(List("--rules", "no-while-loop,NO_SYSTEM_OUT", "--module", ":backend:x", "A.java")) match
      case Result.Success(args) =>
        assertEquals(args.rules, Present(Set("no-while-loop", "NO_SYSTEM_OUT")))
        assertEquals(args.module, Present(":backend:x"))
        assertEquals(args.files, List("A.java"))
      case Result.Failure(outcome) => fail(s"expected Right, got $outcome")

  test("a duplicate live ledger row for one engine makes rules list exit 2 naming the defect"):
    val synthetic =
      """rule_id,engine,severity,status,owner_issue,notes
        |NO_SYSTEM_OUT,java-lint,error,live,issue:005,one
        |NO_SYSTEM_OUT,java-lint,error,live,issue:005,two
        |""".stripMargin
    RuleLedger.parse(synthetic) match
      case Result.Success(rows) =>
        val defects = RuleLedger.duplicateLiveDefects(rows)
        assertEquals(defects.size, 1)
        assert(defects.head.contains("NO_SYSTEM_OUT"))
        assert(defects.head.contains("java-lint"))
      case Result.Failure(message) => fail(s"synthetic ledger must parse: $message")

  test("cross-engine live pairs are legitimate and never a ledger defect"):
    val synthetic =
      """rule_id,engine,severity,status,owner_issue,notes
        |no-boolean-flag-state,ast-grep,error,live,issue:004,one
        |no-boolean-flag-state,error-prone,warning,live,issue:006,two
        |no-mutable-accumulator,ast-grep,error,live,issue:004,three
        |no-mutable-accumulator,error-prone,warning,live,issue:006,four
        |""".stripMargin
    RuleLedger.parse(synthetic) match
      case Result.Success(rows) =>
        assertEquals(RuleLedger.duplicateLiveDefects(rows), Nil)
      case Result.Failure(message) => fail(s"synthetic ledger must parse: $message")

  test("the packaged ledger has 160 rows with per-engine live counts summing to the live total"):
    RuleLedger.packagedRows() match
      case Present(rows) =>
        val (total, live, retired) = RuleLedger.counts(rows)
        assertEquals(total, 160)
        assertEquals(live, 150)
        assertEquals(retired, 10)
        val perEngine = EngineId.values.toList.map(engine => RuleLedger.engineCounts(rows, engine))
        assertEquals(perEngine.map(_._1).sum, 160)
        assertEquals(perEngine.map(_._2).sum, 150)
        assertEquals(perEngine.map(_._3).sum, 10)
        assert(
          rows.exists(row =>
            row.ruleId == "no-boolean-flag-state" && row.engine == EngineId.AstGrep && row.status == LedgerStatus.Live
          )
        )
        assert(
          rows.exists(row =>
            row.ruleId == "no-boolean-flag-state" && row.engine == EngineId.ErrorProne && row.status == LedgerStatus.Live
          )
        )
        assertEquals(RuleLedger.duplicateLiveDefects(rows), Nil)
      case Absent => fail("packaged ledger resource must be present on the test classpath")
end AllCommandSuite
