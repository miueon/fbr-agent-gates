package fbrgates.cli

import com.mylocal.errorprone.{
  ErrorProneChildPlan,
  ErrorProneChildPolicy,
  ErrorProneChildPolicyError,
  ErrorProneChildRule,
  ErrorProneScan,
  ErrorProneSemanticKey
}
import fbrgates.rules.{EngineId, KeyComponent, RatchetComparison, SemanticIdentity, Severity}
import kyo.{Absent, Present, Result}

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.Base64

class ErrorPronePolicySuite extends munit.FunSuite:

  private val ErrorProneChildLauncherLegacyOverrideEnv = "FBR_GATES_ERROR_PRONE_PLAN_OVERRIDE"
  private val ruleId                                   = "NO_IMPERATIVE_FOR_LOOPS"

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

  private def fullPlan(): ErrorProneChildPlan =
    ErrorProneChildPlan(
      ErrorProneScan.catalogRuleIds.toList.sorted.map(rule =>
        if rule == ruleId then childRule(severity = Severity.Info, include = List("src/**"))
        else ErrorProneChildRule(rule, isEnabled = true, Severity.Warning, Nil, Nil)
      )
    )

  private def decodeExpectingFailure(text: String): ErrorProneChildPolicyError =
    ErrorProneChildPolicy.decode(text, ErrorProneScan.catalogRuleIds) match
      case Result.Failure(error) => error
      case other                 => fail(s"expected decode failure, got $other")

  private def decodeExpectingSuccess(text: String) =
    ErrorProneChildPolicy.decode(text, ErrorProneScan.catalogRuleIds) match
      case Result.Success(plan) => plan
      case other                => fail(s"expected decode success, got $other")

  private def b64Of(value: String): String =
    Base64.getEncoder.encodeToString(value.getBytes(StandardCharsets.UTF_8))

  private def rowFor(ruleRuleId: String, enabled: String, severity: String): String =
    List(b64Of(ruleRuleId), enabled, severity, "", "").mkString(" ")

  test("E5/codec: child plan round-trips and rejects malformed/version-mismatched payloads"):
    val plan      = fullPlan()
    val encoded   = ErrorProneChildPolicy.encode(plan)
    val roundTrip = ErrorProneChildPolicy.decode(encoded, ErrorProneScan.catalogRuleIds)
    assertEquals(roundTrip, Result.succeed(plan))
    assertEquals(decodeExpectingFailure("ep-child/v1\nx").code, "EP_CHILD_PLAN_UNSUPPORTED_VERSION")
    assertEquals(decodeExpectingFailure("ep-child/v2\nnot-a-rule").code, "EP_CHILD_PLAN_MALFORMED")
    assertEquals(decodeExpectingFailure("").code, "EP_CHILD_PLAN_MALFORMED")
    assertEquals(decodeExpectingFailure("ep-child/v2").code, "EP_CHILD_PLAN_INCOMPLETE_RULE_SET")

  test("E5/codec-strict: bad enabled token, unknown/duplicate/incomplete rules, bad severity, truncated row"):
    val rows = ErrorProneScan.catalogRuleIds.toList.sorted.map(rule => rowFor(rule, "1", "warning"))
    val tamperedEnabled = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then rowFor(ruleId, "X", "warning") else row
    }
    assertEquals(
      decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + tamperedEnabled.mkString("\n")).code,
      "EP_CHILD_PLAN_MALFORMED"
    )
    val unknownRows = rowFor("NO_SUCH_RULE", "1", "warning") :: rows.tail
    assertEquals(
      decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + unknownRows.mkString("\n")).code,
      "EP_CHILD_PLAN_UNKNOWN_RULE"
    )
    val duplicateRows = rows.head :: rows
    assertEquals(
      decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + duplicateRows.mkString("\n")).code,
      "EP_CHILD_PLAN_DUPLICATE_RULE"
    )
    val incompleteRows = rows.tail
    val incomplete     = decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + incompleteRows.mkString("\n"))
    assertEquals(incomplete.code, "EP_CHILD_PLAN_INCOMPLETE_RULE_SET")
    val badSeverity = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then rowFor(ruleId, "1", "fatal") else row
    }
    assertEquals(
      decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + badSeverity.mkString("\n")).code,
      "EP_CHILD_PLAN_MALFORMED"
    )
    val truncatedRows = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then b64Of(ruleId) + " 1 warning" else row
    }
    assertEquals(
      decodeExpectingFailure(ErrorProneChildPolicy.version + "\n" + truncatedRows.mkString("\n")).code,
      "EP_CHILD_PLAN_MALFORMED"
    )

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
        1,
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

  test("E2/exit-consistency: forged exit 0 with error findings is engine-unavailable, never Clean"):
    val forged = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(0, List("FBRGATES_EP/1 completed pid=1", findingWith("error")), Nil)
    )
    assertEquals(forged.exitCode, ExitCodes.EngineUnavailable)
    val rejectedButZero = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(
        0,
        List(
          "FBRGATES_EP/1 policy-rejected pid=1",
          "EP_CHILD_PLAN_MISSING: error-prone child plan payload is missing (lost parent plan); refusing to scan"
        ),
        Nil
      )
    )
    assertEquals(rejectedButZero.exitCode, ExitCodes.EngineUnavailable)
    val usageButZero = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(0, List("FBRGATES_EP/1 usage pid=1"), Nil)
    )
    assertEquals(usageButZero.exitCode, ExitCodes.EngineUnavailable)
    val incompleteButZero = TestRuntime.runSync(
      ErrorProneCommand.outcomeFromWorker(0, List("FBRGATES_EP/1 incomplete pid=1"), Nil)
    )
    assertEquals(incompleteButZero.exitCode, ExitCodes.EngineUnavailable)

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

  test("exception identity is Absent when no resolved declaration was recorded"):
    val dir    = Files.createTempDirectory("ep-exception-ambiguous")
    val source = dir.resolve("TopLevelException.java")
    assertEquals(
      ErrorProneSemanticKey.exceptionIdentityFor("no-misplaced-owned-exception", ":backend:fixtures", source),
      Absent
    )
    assertEquals(ErrorProneSemanticKey.exceptionIdentityFor("no-misplaced-owned-exception", " ", source), Absent)
    assertEquals(
      ErrorProneSemanticKey.exceptionIdentityFor("NO_IMPERATIVE_FOR_LOOPS", ":backend:fixtures", source),
      Absent
    )

  private def packagedJarForTests(): kyo.Path =
    def fromFile(candidate: java.nio.file.Path): kyo.Maybe[kyo.Path] =
      if Files.isRegularFile(candidate) then Present(kyo.Path(candidate.toString)) else Absent
    def findPackagedJar(root: java.nio.file.Path): kyo.Maybe[kyo.Path] =
      val jarName = s"fbr-gates-${GateVersion.version}.jar"
      List(root.resolve(s"modules/cli/target/$jarName"), root.resolve(s"target/$jarName"))
        .foldLeft[kyo.Maybe[kyo.Path]](Absent) { (acc, candidate) =>
          acc match
            case Present(_) => acc
            case Absent     => fromFile(candidate)
        }
    def repoRoot: java.nio.file.Path =
      val cwd    = java.nio.file.Paths.get("").toAbsolutePath.normalize()
      val parent = cwd.getParent
      if parent != null && Files.isRegularFile(parent.resolve("scripts/root-bleep.mjs")) then parent else cwd
    def buildPackagedJar(root: java.nio.file.Path): Unit =
      val process = new ProcessBuilder("node", "scripts/root-bleep.mjs", "package")
        .directory(root.toFile)
        .redirectErrorStream(true)
        .start()
      val output   = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
      val exitCode = process.waitFor()
      if exitCode != 0 then fail(s"packaged jar build failed (exit $exitCode):\n$output")
    ErrorProneChildLauncher.selfJar match
      case Present(p) => p
      case Absent =>
        val root = repoRoot
        findPackagedJar(root) match
          case Present(p) => p
          case Absent =>
            buildPackagedJar(root)
            findPackagedJar(root) match
              case Present(p) => p
              case Absent =>
                fail(
                  s"packaged jar build exited 0 but fbr-gates-${GateVersion.version}.jar is still missing under $root"
                )
  end packagedJarForTests

  test("E2/real-child-JVM: tampered payloads are rejected fail-closed in the real child"):
    val jar  = packagedJarForTests()
    val args = List("LoopProbe.java")
    val rows = ErrorProneScan.catalogRuleIds.toList.sorted.map(rule => rowFor(rule, "1", "warning"))
    def faultPayload(rowsIn: List[String], version: String = ErrorProneChildPolicy.version): String =
      b64Of(version + "\n" + rowsIn.mkString("\n"))
    val enabledX = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then rowFor(ruleId, "X", "warning") else row
    }
    val unknown    = rowFor("NO_SUCH_RULE", "1", "warning") :: rows.tail
    val duplicate  = rows.head :: rows
    val incomplete = rows.tail
    val badSeverity = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then rowFor(ruleId, "1", "fatal") else row
    }
    val truncated = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then b64Of(ruleId) + " 1 warning" else row
    }
    val wrongFields = rows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then row + " extra" else row
    }
    val arms: List[(String, kyo.Maybe[String], String)] = List(
      ("missing", Absent, "EP_CHILD_PLAN_MISSING"),
      ("empty", Present(""), "EP_CHILD_PLAN_MISSING"),
      ("invalid-base64", Present("!!!not-base64!!!"), "EP_CHILD_PLAN_MALFORMED"),
      ("wrong-version", Present(faultPayload(rows, "ep-child/v1")), "EP_CHILD_PLAN_UNSUPPORTED_VERSION"),
      ("header-only", Present(b64Of(ErrorProneChildPolicy.version)), "EP_CHILD_PLAN_INCOMPLETE_RULE_SET"),
      ("truncated", Present(faultPayload(truncated)), "EP_CHILD_PLAN_MALFORMED"),
      ("wrong-field-count", Present(faultPayload(wrongFields)), "EP_CHILD_PLAN_MALFORMED"),
      ("enabled-X", Present(faultPayload(enabledX)), "EP_CHILD_PLAN_MALFORMED"),
      ("invalid-severity", Present(faultPayload(badSeverity)), "EP_CHILD_PLAN_MALFORMED"),
      ("unknown-rule", Present(faultPayload(unknown)), "EP_CHILD_PLAN_UNKNOWN_RULE"),
      ("duplicate-rule", Present(faultPayload(duplicate)), "EP_CHILD_PLAN_DUPLICATE_RULE"),
      ("incomplete-set", Present(faultPayload(incomplete)), "EP_CHILD_PLAN_INCOMPLETE_RULE_SET")
    )
    arms.foreach { case (name, payload, code) =>
      val child = TestRuntime.runAsync(ErrorProneChildLauncher.launch(args, jar, Absent, payload))
      child match
        case Result.Success(result) =>
          val header = result.stdoutLines.headOption.getOrElse("")
          assertEquals(result.exitCode, ExitCodes.Usage, "arm " + name + ": " + header)
          assert(
            result.stdoutLines.exists(_.contains(code)),
            "arm " + name + " missing " + code + ": " + result.stdoutLines.mkString(" | ")
          )
          val outcome = TestRuntime.runSync(
            ErrorProneCommand.outcomeFromWorker(result.exitCode, result.stdoutLines, result.stderrLines)
          )
          assertEquals(outcome.exitCode, ExitCodes.Usage, "arm " + name + " parent outcome")
        case other => fail("arm " + name + ": unexpected child result " + other)
    }
    // positive control: a complete legal payload reaches the child and is accepted
    val valid   = b64Of(ErrorProneChildPolicy.encode(fullPlan()))
    val okChild = TestRuntime.runAsync(ErrorProneChildLauncher.launch(args, jar, Absent, Present(valid)))
    okChild match
      case Result.Success(result) =>
        assert(
          !result.stdoutLines.headOption.getOrElse("").contains("policy-rejected"),
          result.stdoutLines.mkString("\n")
        )
      case other => fail(s"positive control: unexpected child result $other")
    end match

  test("E2/legacy-override-production-cli: ambient PLAN_OVERRIDE cannot suppress a promoted Error"):
    val jar     = packagedJarForTests()
    val scratch = Files.createTempDirectory("ep-legacy-override-cli")
    Files.writeString(
      scratch.resolve("settings.gradle.kts"),
      "rootProject.name = \"gates-legacy-override-probe\"\ninclude(\"backend:service\")\n"
    )
    Files.writeString(scratch.resolve("build.gradle.kts"), "// synthetic probe root\n")
    Files.writeString(
      scratch.resolve(".fbr-gates.json"),
      "{\n  \"rules\": {\n    \"error-prone\": {\n      \"NO_IMPERATIVE_FOR_LOOPS\": { \"severity\": \"error\" }\n    }\n  }\n}\n"
    )
    val probeDir = scratch.resolve("backend/service/src/main/java/probe")
    Files.createDirectories(probeDir)
    val loopProbe =
      """package probe;

public class LoopProbe {
    public void run() {
        for (int i = 0; i < 3; i++) {
            System.out.println(i);
        }
    }
}
"""
    Files.writeString(probeDir.resolve("LoopProbe.java"), loopProbe)
    // Baseline = the real effective plan for this fixture+config, derived the same way production
    // does: packaged defaults from the ledger (every EP rule enabled at warning, no include/exclude;
    // cf. rules/rule-ledger.csv and ProjectPolicy.packagedResolvedRules) with the project config
    // promotion NO_IMPERATIVE_FOR_LOOPS severity=error applied. Constructed explicitly here (no
    // fullPlan() reuse: that helper demotes the loop rule to Info, which would drift the baseline).
    val baselineRows =
      ErrorProneScan.catalogRuleIds.toList.sorted.map { rule =>
        val severity = if rule == ruleId then "error" else "warning"
        rowFor(rule, "1", severity)
      }
    val baselineText = ErrorProneChildPolicy.version + "\n" + baselineRows.mkString("\n")
    val baselinePlan = decodeExpectingSuccess(baselineText)
    val loopBaseline = baselinePlan.rules.find(_.ruleId == ruleId).getOrElse(fail("baseline missing loop rule"))
    assert(loopBaseline.isEnabled && loopBaseline.severity == Severity.Error, "baseline loop rule: " + loopBaseline)
    assert(loopBaseline.include.isEmpty && loopBaseline.exclude.isEmpty, "baseline loop scopes: " + loopBaseline)
    // Bypass payload = baseline with ONLY the NO_IMPERATIVE_FOR_LOOPS enabled token changed 1->0.
    // Severity stays "error"; include/exclude and every other row stay byte-identical.
    val bypassRows = baselineRows.map { row =>
      if row.startsWith(b64Of(ruleId) + " ") then rowFor(ruleId, "0", loopBaseline.severity.render) else row
    }
    val bypassText  = ErrorProneChildPolicy.version + "\n" + bypassRows.mkString("\n")
    val baselineDec = decodeExpectingSuccess(baselineText)
    val bypassDec   = decodeExpectingSuccess(bypassText)
    assertEquals(bypassDec.rules.size, baselineDec.rules.size, "bypass row count")
    val baselineById = baselineDec.rules.map(r => r.ruleId -> r).toMap
    val bypassById   = bypassDec.rules.map(r => r.ruleId -> r).toMap
    baselineById.foreach { case (id, base) =>
      val bypass = bypassById.getOrElse(id, fail("bypass missing rule " + id))
      if id == ruleId then assert(!bypass.isEnabled && base.isEnabled, "loop enabled flip: " + base + " -> " + bypass)
      else assertEquals(bypass, base, "non-loop row drifted: " + id)
    }
    assertEquals(bypassById(ruleId).severity, Severity.Error, "loop severity must stay error")
    assertEquals(bypassById(ruleId).include, baselineById(ruleId).include, "loop include drifted")
    assertEquals(bypassById(ruleId).exclude, baselineById(ruleId).exclude, "loop exclude drifted")
    val legacyBypass = b64Of(bypassText)
    val javaBin      = java.nio.file.Paths.get(java.lang.System.getProperty("java.home"), "bin", "java").toString
    val cliArgs = List(
      javaBin,
      "-jar",
      jar.toString,
      "error-prone",
      "--module",
      ":backend:service",
      "backend/service/src/main/java/probe/LoopProbe.java"
    )
    def runCli(extraEnv: Map[String, String]): (Int, String) =
      val builder = new ProcessBuilder(cliArgs*)
      builder.directory(scratch.toFile)
      extraEnv.foreach { case (key, value) => builder.environment().put(key, value) }
      builder.redirectErrorStream(true)
      val process = builder.start()
      val output  = new String(process.getInputStream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      process.waitFor()
      (process.exitValue(), output)
    end runCli
    val (normalExit, normalOut) = runCli(Map.empty)
    assertEquals(normalExit, ExitCodes.FindingsAtError, "Arm A (no override env): " + normalOut)
    assert(
      normalOut.contains("NO_IMPERATIVE_FOR_LOOPS (error, error-prone)"),
      "Arm A missing promoted Error finding: " + normalOut
    )
    val (bypassExit, bypassOut) =
      runCli(Map(ErrorProneChildLauncherLegacyOverrideEnv -> legacyBypass))
    assertEquals(bypassExit, ExitCodes.FindingsAtError, "Arm B (legacy bypass attempt): " + bypassOut)
    assert(
      bypassOut.contains("NO_IMPERATIVE_FOR_LOOPS (error, error-prone)"),
      "Arm B: legacy override env suppressed the promoted Error (backdoor present): " + bypassOut
    )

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

  test("exception identity binds resolved types through the real child JVM"):
    val jar = packagedJarForTests()
    val dir = Files.createTempDirectory("ep-exception-identity")
    def write(relative: String, content: String): Unit =
      val path = dir.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, content)
      ()
    write("settings.gradle.kts", "rootProject.name = \"exception-identity-probe\"\ninclude(\"backend:fixtures\")\n")
    write("build.gradle.kts", "// probe\n")
    write(
      "backend/fixtures/src/main/java/core/framework/log/ErrorCode.java",
      "package core.framework.log;\npublic interface ErrorCode { String errorCode(); }\n"
    )
    write(
      "backend/fixtures/src/main/java/app/probe/TopLevelException.java",
      "package app.probe;\npublic class TopLevelException extends RuntimeException {\n  public TopLevelException(String message) { super(message); }\n}\n"
    )
    write(
      "backend/fixtures/src/main/java/app/probe/NestedProbe.java",
      "package app.probe;\npublic class NestedProbe {\n  static class VisibleFailure extends RuntimeException {\n    VisibleFailure(String message) { super(message); }\n  }\n}\n"
    )
    write(
      "backend/fixtures/src/main/java/app/probe/NestedPrivateProbe.java",
      "package app.probe;\npublic class NestedPrivateProbe {\n  private static class HiddenFailure extends RuntimeException {\n    HiddenFailure(String message) { super(message); }\n  }\n}\n"
    )
    write(
      "backend/fixtures/src/main/java/app/probe/exception/GoodException.java",
      "package app.probe.exception;\nimport core.framework.log.ErrorCode;\npublic class GoodException extends RuntimeException implements ErrorCode {\n  public GoodException(String message) { super(message); }\n  @Override public String errorCode() { return \"GOOD\"; }\n}\n"
    )
    val exceptionRules = Set("no-misplaced-owned-exception", "no-owned-exception-without-errorcode")
    val plan = ErrorProneChildPlan(
      ErrorProneScan.catalogRuleIds.toList.sorted.map(rule =>
        ErrorProneChildRule(
          rule,
          isEnabled = true,
          if exceptionRules.contains(rule) then Severity.Error else Severity.Warning,
          Nil,
          Nil
        )
      )
    )
    val payload = Present(b64Of(ErrorProneChildPolicy.encode(plan)))
    val main    = "backend/fixtures/src/main/java"
    val args = List(
      s"$main/core/framework/log/ErrorCode.java",
      s"$main/app/probe/TopLevelException.java",
      s"$main/app/probe/NestedProbe.java",
      s"$main/app/probe/NestedPrivateProbe.java",
      s"$main/app/probe/exception/GoodException.java"
    )
    val child =
      TestRuntime.runAsync(ErrorProneChildLauncher.launch(args, jar, Present(kyo.Path(dir.toString)), payload))
    child match
      case Result.Success(result) =>
        assertEquals(
          result.exitCode,
          ExitCodes.FindingsAtError,
          result.stdoutLines.mkString("\n") + result.stderrLines.mkString("\n")
        )
        val scan = TestRuntime.runSync(
          ErrorProneCommand.scanWorkerResult(result.exitCode, result.stdoutLines, result.stderrLines)
        )
        def exceptionIdentity(rule: String, qualifiedType: String, obligation: String): SemanticIdentity =
          SemanticIdentity(
            EngineId.ErrorProne,
            rule,
            ":backend:fixtures",
            List(KeyComponent("type", qualifiedType), KeyComponent("obligation", obligation))
          )
        val expected = Set(
          exceptionIdentity("no-misplaced-owned-exception", "app.probe.TopLevelException", "placement"),
          exceptionIdentity("no-owned-exception-without-errorcode", "app.probe.TopLevelException", "errorcode"),
          exceptionIdentity("no-misplaced-owned-exception", "app.probe.NestedProbe.VisibleFailure", "placement"),
          exceptionIdentity("no-owned-exception-without-errorcode", "app.probe.NestedProbe.VisibleFailure", "errorcode")
        )
        val identities = scan.findings.flatMap(_.semanticIdentity.toList).toSet
        val rendered   = scan.findings.map(finding => s"${finding.file}:${finding.line} ${finding.rule}").mkString("\n")
        assertEquals(identities, expected, rendered)
        assert(!scan.findings.exists(_.file.contains("NestedPrivateProbe")), rendered)
        assert(!scan.findings.exists(_.file.contains("GoodException")), rendered)
      case other => fail(s"unexpected child result $other")
    end match
end ErrorPronePolicySuite
