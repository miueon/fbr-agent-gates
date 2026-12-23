package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.Absent

import java.nio.charset.StandardCharsets
import java.util.Base64

class ErrorProneCommandSuite extends munit.FunSuite:

  private def encode(value: String): String =
    Base64.getEncoder.encodeToString(value.getBytes(StandardCharsets.UTF_8))

  test("required flags are the single ten-export constant plus the unsafe allow flag"):
    assertEquals(ErrorProneChildLauncher.requiredFlags.size, 11)
    assertEquals(
      ErrorProneChildLauncher.requiredFlags.count(_.startsWith("--add-exports=jdk.compiler/com.sun.tools.javac.")),
      10
    )
    assertEquals(ErrorProneChildLauncher.requiredFlags.last, "--sun-misc-unsafe-memory-access=allow")
    assert(!ErrorProneChildLauncher.requiredFlagsDescription.contains("-Xmx"))

  test("the top-level help does not list the internal worker path"):
    val text = Cli.helpText.mkString("\n")
    assert(!text.contains(ErrorProneChildLauncher.workerCommand))
    assert(text.contains("error-prone"))

  test("the worker path fails closed without the launcher marker"):
    val outcome = Cli.run(List(ErrorProneChildLauncher.workerCommand, "--help"))
    assertEquals(outcome.exitCode, ExitCodes.EngineUnavailable)
    assertEquals(outcome.stdout, Nil)
    assert(outcome.stderr.head.contains(ErrorProneChildLauncher.markerEnvironmentVariable))

  test("a completed worker result maps warnings to the 009 record and exits 0"):
    val finding =
      s"FBRGATES_EP_FINDING ${encode("backend/A.java")} 12 ${encode("no-parameter-mutation")} warning ${encode("[NO_PARAMETER_MUTATION] Parameter mutated. (see https://example.invalid)")}"
    val outcome = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(0, List("FBRGATES_EP/1 completed pid=4242", finding), Nil)
    )
    assertEquals(outcome.exitCode, ExitCodes.Clean)
    assertEquals(outcome.stderr, Nil)
    assertEquals(
      outcome.stdout,
      List("backend/A.java:12: no-parameter-mutation (warning, error-prone) [NO_PARAMETER_MUTATION] Parameter mutated.")
    )
    val mapped = ErrorProneCommand.toFinding("backend/A.java", 12, "no-parameter-mutation", "Mutated.", "warning")
    assertEquals(mapped.engine, EngineId.ErrorProne)
    assertEquals(mapped.witness, "error-prone@no-parameter-mutation")
    assertEquals(mapped.severity, Severity.Warning)
    assertEquals(mapped.span, Absent)

  test("worker scan errors exit 1 and stay off stdout"):
    val errorLine = s"FBRGATES_EP_ERROR ${encode("File not found: Missing.java")}"
    val outcome = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(1, List("FBRGATES_EP/1 completed pid=4242", errorLine), Nil)
    )
    assertEquals(outcome.exitCode, ExitCodes.FindingsAtError)
    assertEquals(outcome.stdout, Nil)
    assertEquals(outcome.stderr, List("error: File not found: Missing.java"))

  test("help and usage worker results keep their lines and exit codes"):
    val help =
      TestRuntime.runSync(ErrorProneCommand.outcomeFromWorker(0, List("FBRGATES_EP/1 help pid=1", "Usage: ..."), Nil))
    assertEquals(help.exitCode, ExitCodes.Clean)
    assertEquals(help.stdout, List("Usage: ..."))
    val usage = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(2, List("FBRGATES_EP/1 usage pid=1", "At least one..."), Nil)
    )
    assertEquals(usage.exitCode, ExitCodes.Usage)
    assertEquals(usage.stdout, Nil)
    assertEquals(usage.stderr, List("At least one..."))

  test("incomplete worker results and missing protocol headers exit 3 naming the JDK and flags"):
    val incomplete = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        3,
        List("FBRGATES_EP/1 incomplete pid=1", "incomplete semantic execution for module :backend:x: offline"),
        Nil
      )
    )
    assertEquals(incomplete.exitCode, ExitCodes.EngineUnavailable)
    assert(incomplete.stderr.head.contains("incomplete semantic execution"))
    val rejected =
      TestRuntime.runSync(ErrorProneCommand.outcomeFromWorker(1, Nil, List("Unrecognized option: --bogus")))
    assertEquals(rejected.exitCode, ExitCodes.EngineUnavailable)
    assertEquals(rejected.stdout, Nil)
    val diagnostic = rejected.stderr.mkString("\n")
    assert(diagnostic.contains(System.getProperty("java.version")))
    assert(diagnostic.contains("--add-exports=jdk.compiler/com.sun.tools.javac.api=ALL-UNNAMED"))
    assert(diagnostic.contains("--sun-misc-unsafe-memory-access=allow"))
    assert(diagnostic.contains("Unrecognized option: --bogus"))
end ErrorProneCommandSuite
