package fbrgates.cli

import com.mylocal.errorprone.{ErrorProneResult, ErrorProneScan}

class CliHelpSuite extends munit.FunSuite:

  private val legacyPlaceholder: String = 60.toChar.toString + "tool" + 62.toChar.toString

  private def assertNoLegacy(text: String): Unit =
    assert(!text.contains(legacyPlaceholder), "help must not contain the legacy placeholder")
    assert(!text.contains("java-lint.sc"), "help must not reference the legacy java-lint script")
    assert(!text.contains("error-prone-scan.sc"), "help must not reference the legacy error-prone script")

  test("root --help is a self-contained guide with commands, examples, exits, environment and troubleshooting"):
    val outcome = Cli.run(List("--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("Usage: fbr-gates COMMAND [options]"))
    assert(text.contains("shape"))
    assert(text.contains("java-lint"))
    assert(text.contains("error-prone"))
    assert(text.contains("doctor"))
    assert(text.contains("./lint.sh doctor"))
    assert(text.contains("--format human|json"))
    assert(text.contains("--module"))
    assert(text.contains("--changed"))
    assert(text.contains("bash lint.sh all --changed"))
    assert(text.contains("HEAD"))
    assert(text.contains("FBR_GATES_OFFLINE=1"))
    assert(text.contains("FBR_GATES_NATIVE_JAR"))
    assert(text.contains("Exit codes:"))
    assert(text.contains("engine unavailable"))
    assertNoLegacy(text)

  test("shape --help documents format, rules and exit codes"):
    val outcome = Cli.run(List("shape", "--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("fbr-gates shape [--format human|json] [--rules"))
    assert(text.contains("--changed"))
    assert(text.contains("HEAD"))
    assert(text.contains("Exit codes:"))
    assertNoLegacy(text)

  test("java-lint --help documents modules, examples and exit codes without legacy scripts"):
    val outcome = TestRuntime.runAsync(JavaLintCommand.run(List("--help")))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("fbr-gates java-lint [--format human|json] [--module"))
    assert(text.contains("mixed-module batches are supported"))
    assert(text.contains("--changed"))
    assert(text.contains("HEAD"))
    assert(text.contains("./lint.sh java-lint --rules NO_SYSTEM_OUT"))
    assert(text.contains("Exit codes:"))
    assertNoLegacy(text)

  test("error-prone --help documents module and source-set dispatch and lists 10 checks"):
    TestRuntime.runAsync(ErrorProneScan.invoke(Array("--help"))) match
      case ErrorProneResult.Help(lines) =>
        val text = lines.mkString("\n")
        assert(text.contains("fbr-gates error-prone [--format human|json] [--module"))
        assert(text.contains("mixed-module batches are supported"))
        assert(text.contains("--changed"))
        assert(text.contains("HEAD"))
        assert(!text.contains("issue 031"))
        assert(!text.contains("issue 032"))
        assert(!text.contains("mixed-module batches are not supported yet"))
        assert(!text.contains("not fully supported yet"))
        assert(text.contains("rejects inputs owned by a different module"))
        assert(text.contains("never silently skipped"))
        assert(text.contains("partitioned by module and"))
        assert(text.contains("resolved test compileClasspath"))
        assert(text.contains("main compileClasspath"))
        assert(text.contains("fails the scan closed"))
        assertEquals(lines.count(_.startsWith("  - ")), 10)
        assertNoLegacy(text)
      case other =>
        fail(s"expected error-prone help, got $other")

  test("all --help documents merged exits and module plus source-set error-prone dispatch"):
    val outcome = Cli.run(List("all", "--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("fbr-gates all [--format human|json] [--rules"))
    assert(text.contains("bash lint.sh all --changed"))
    assert(text.contains("--changed"))
    assert(text.contains("strongest engine exit code"))
    assert(text.contains("supports mixed-module batches"))
    assert(!text.contains("(issue 031)"))
    assert(!text.contains("issue 032"))
    assert(!text.contains("not fully"))
    assert(text.contains("--module rejects"))
    assert(!text.contains("mixed-module batch fails that part"))
    assert(text.contains("--module :backend:service"))
    assert(text.contains("separate Gradle source-set groups"))
    assertNoLegacy(text)

  test("rules --help documents list discovery and the corpus test"):
    val outcome = Cli.run(List("rules", "--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("rules list [--engine ast-grep|java-lint|error-prone]"))
    assert(text.contains("rules test"))
    assertNoLegacy(text)
    val listOutcome = Cli.run(List("rules", "list", "--help"))
    assertEquals(listOutcome.exitCode, ExitCodes.Clean)
    assert(listOutcome.stdout.mkString("\n").contains("--engine"))

  test("doctor --help exits 0 while other doctor arguments stay usage errors"):
    val outcome = Cli.run(List("doctor", "--help"))
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    val text = outcome.stdout.mkString("\n")
    assert(text.contains("Usage: fbr-gates doctor"))
    assert(text.contains("Takes no arguments"))
    assertNoLegacy(text)
    val bogus = Cli.run(List("doctor", "--bogus"))
    assertEquals(bogus.exitCode, ExitCodes.Usage)
    assert(bogus.stderr.head.contains("doctor takes no arguments"))
end CliHelpSuite
