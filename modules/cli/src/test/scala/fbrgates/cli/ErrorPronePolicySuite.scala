package fbrgates.cli

import com.mylocal.errorprone.{ErrorProneChildPlan, ErrorProneChildPolicy, ErrorProneChildRule, ErrorProneSemanticKey}
import fbrgates.rules.{EngineId, KeyComponent, RatchetComparison, SemanticIdentity, Severity}
import kyo.{Absent, Result}

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.Base64

class ErrorPronePolicySuite extends munit.FunSuite:

  private val ruleId = "NO_IMPERATIVE_FOR_LOOPS"

  private def childRule(
      isEnabled: Boolean = true,
      severity: Severity = Severity.Warning,
      include: List[String] = Nil,
      exclude: List[String] = Nil
  ): ErrorProneChildRule =
    ErrorProneChildRule(ruleId, isEnabled, severity, include, exclude)

  private def findingWith(
      severity: String,
      rule: String = ruleId,
      file: String = "src/A.java",
      line: Int = 7
  ): String =
    val b64     = (value: String) => Base64.getEncoder.encodeToString(value.getBytes(StandardCharsets.UTF_8))
    val message = b64("[NO_IMPERATIVE_FOR_LOOPS] loop")
    s"FBRGATES_EP_FINDING ${b64(file)} $line ${b64(rule)} $severity $message"

  test("E5/codec: child plan round-trips and rejects malformed/version-mismatched payloads"):
    val plan      = ErrorProneChildPlan(List(childRule(severity = Severity.Info, include = List("src/**"))))
    val encoded   = ErrorProneChildPolicy.encode(plan)
    val roundTrip = ErrorProneChildPolicy.decode(encoded)
    assertEquals(roundTrip, Result.succeed(plan))
    val versioned = ErrorProneChildPolicy.decode("ep-child/v1\nx")
    versioned match
      case Result.Failure(error) => assertEquals(error.code, "EP_CHILD_PLAN_UNSUPPORTED_VERSION")
      case other                 => fail(s"expected unsupported version, got $other")
    val malformed = ErrorProneChildPolicy.decode("ep-child/v2\nnot-a-rule")
    malformed match
      case Result.Failure(error) => assertEquals(error.code, "EP_CHILD_PLAN_MALFORMED")
      case other                 => fail(s"expected malformed, got $other")

  test("E-scope: include/exclude glob gating"):
    val rule = childRule(include = List("src/**"), exclude = List("**/Legacy.java"))
    assert(ErrorProneChildPolicy.inScope(rule, "src/main/A.java"))
    assert(!ErrorProneChildPolicy.inScope(rule, "src/main/Legacy.java"))
    assert(!ErrorProneChildPolicy.inScope(rule, "test/A.java"))

  test("E1/severity: demoted severity is reported at render, never hardcoded Warning"):
    val demoted = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        0,
        List("FBRGATES_EP/1 completed pid=1", findingWith("info")),
        Nil
      )
    )
    assertEquals(demoted.exitCode, ExitCodes.Clean)
    assert(demoted.stdout.head.contains("(info, error-prone)"), demoted.stdout.mkString("\n"))
    val promoted = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        0,
        List("FBRGATES_EP/1 completed pid=1", findingWith("error")),
        Nil
      )
    )
    assertEquals(promoted.exitCode, ExitCodes.FindingsAtError)
    assert(promoted.stdout.head.contains("(error, error-prone)"), promoted.stdout.mkString("\n"))

  test("E1/broken-compile: errors block regardless of demotion"):
    val b64 = (value: String) => Base64.getEncoder.encodeToString(value.getBytes(StandardCharsets.UTF_8))
    val outcome = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        1,
        List(
          "FBRGATES_EP/1 completed pid=1",
          findingWith("info"),
          "FBRGATES_EP_ERROR " + b64("src/A.java:7: cannot find symbol")
        ),
        Nil
      )
    )
    assertEquals(outcome.exitCode, ExitCodes.FindingsAtError)
    assert(outcome.stderr.head.contains("cannot find symbol"), outcome.stderr.mkString("\n"))

  test("E2/policy-rejected: malformed child payload fails closed as Usage"):
    val outcome = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        2,
        List(
          "FBRGATES_EP/1 policy-rejected pid=1",
          "EP_CHILD_PLAN_MALFORMED: malformed error-prone child plan payload: bad"
        ),
        Nil
      )
    )
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("EP_CHILD_PLAN_MALFORMED"), outcome.stderr.mkString("\n"))

  test("E5/provider: identity survives line movement between two source texts"):
    val before =
      """public class A {
  void run() {
    for (int i = 0; i < 3; i++) { System.out.println(i); }
  }
}
"""
    val after =
      """public class A {

  // moved down
  void run() {

    for (int i = 0; i < 3; i++) { System.out.println(i); }
  }
}
"""
    val dir     = Files.createTempDirectory("ep-policy-provider")
    val beforeP = dir.resolve("A.java")
    val afterP  = dir.resolve("A.java")
    Files.writeString(beforeP, before)
    val beforeId = ErrorProneSemanticKey.identityFor(ruleId, "app", beforeP, 3)
    Files.writeString(afterP, after)
    val afterId = ErrorProneSemanticKey.identityFor(ruleId, "app", afterP, 6)
    assertEquals(afterId, beforeId)
    val other = ErrorProneSemanticKey.identityFor("NO_SYSTEM_OUT_IN_PRODUCTION", "app", afterP, 6)
    assertEquals(other, Absent)

  test("E3/twins: same rule id under ErrorProne never matches JavaLint identity"):
    val ep = SemanticIdentity(
      EngineId.ErrorProne,
      ruleId,
      "app",
      List(KeyComponent("method", "run"), KeyComponent("ordinal", "1"))
    )
    val jl = SemanticIdentity(
      EngineId.JavaLint,
      ruleId,
      "app",
      List(KeyComponent("method", "run"), KeyComponent("ordinal", "1"))
    )
    val baseline   = fbrgates.rules.IdentitySet.withSorted(List(ep))
    val current    = fbrgates.rules.IdentitySet.withSorted(List(jl))
    val comparison = RatchetComparison.compare(current, baseline, fbrgates.rules.CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, List(jl))
    assertEquals(comparison.retained, Nil)
    assertEquals(comparison.resolvedCandidates, List(ep))
end ErrorPronePolicySuite
