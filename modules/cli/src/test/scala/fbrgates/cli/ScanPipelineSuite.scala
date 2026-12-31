package fbrgates.cli

import fbrgates.rules.{EngineId, IdentitySet, KeyComponent, RatchetLedgerCodec, SemanticIdentity, Severity}
import kyo.{Absent, Present, Result}

import java.nio.file.{Files, Path}

class ScanPipelineSuite extends munit.FunSuite:

  private val identity = SemanticIdentity(
    EngineId.JavaLint,
    "service-owner-naming-grammar",
    ":adhoc",
    List(
      KeyComponent("type", "AppWorker"),
      KeyComponent("subcheck", "static-namespace-missing-postfix"),
      KeyComponent("package", "app.service")
    )
  )

  private val baseline: IdentitySet = IdentitySet.withSorted(List(identity))

  private def finding(severity: Severity, withIdentity: Boolean): Finding =
    Finding(
      file = "src/AppWorker.java",
      line = 3,
      span = Absent,
      rule = "service-owner-naming-grammar",
      severity = severity,
      engine = EngineId.JavaLint,
      message = "static-only namespace lacks an approved semantic postfix",
      witness = "java-lint@service-owner-naming-grammar",
      semanticIdentity = if withIdentity then Present(identity) else Absent
    )

  private def completed(findings: List[Finding], exitFloor: Int = ExitCodes.Clean): EngineScanResult =
    EngineScanResult(findings, Nil, ScanOutcomeClass.Completed, exitFloor)

  test("retained error stays visible and does not block in human and JSON"):
    val error = finding(Severity.Error, withIdentity = true)
    val human = ScanPipeline.outcomeFor(completed(List(error)), FormatOption.Human, baseline)
    assertEquals(human.exitCode, ExitCodes.Clean)
    assert(human.stdout.head.contains("[retained]"), human.stdout.head)
    val json = ScanPipeline.outcomeFor(completed(List(error)), FormatOption.Json, baseline)
    assertEquals(json.exitCode, ExitCodes.Clean)
    assert(json.stdout.head.contains("\"retained\":true"), json.stdout.head)

  test("new error identity blocks and is not marked retained"):
    val error   = finding(Severity.Error, withIdentity = true)
    val outcome = ScanPipeline.outcomeFor(completed(List(error)), FormatOption.Human, IdentitySet.empty)
    assertEquals(outcome.exitCode, ExitCodes.FindingsAtError)
    assert(!outcome.stdout.head.contains("[retained]"), outcome.stdout.head)

  test("identity-less error remains enforceable and can never be retained"):
    val error   = finding(Severity.Error, withIdentity = false)
    val outcome = ScanPipeline.outcomeFor(completed(List(error)), FormatOption.Json, baseline)
    assertEquals(outcome.exitCode, ExitCodes.FindingsAtError)
    assert(outcome.stdout.head.contains("\"retained\":false"), outcome.stdout.head)

  test("demoted retained and demoted new findings both leave the error floor"):
    val demoted = finding(Severity.Warning, withIdentity = true)
    assertEquals(
      ScanPipeline.outcomeFor(completed(List(demoted)), FormatOption.Human, baseline).exitCode,
      ExitCodes.Clean
    )
    assertEquals(
      ScanPipeline.outcomeFor(completed(List(demoted)), FormatOption.Human, IdentitySet.empty).exitCode,
      ExitCodes.Clean
    )

  test("scan-error floor applies only when no error finding carries the outcome"):
    val noFindings = completed(Nil, exitFloor = ExitCodes.FindingsAtError)
    assertEquals(ScanPipeline.outcomeFor(noFindings, FormatOption.Human, baseline).exitCode, ExitCodes.FindingsAtError)
    val retainedError =
      completed(List(finding(Severity.Error, withIdentity = true)), exitFloor = ExitCodes.FindingsAtError)
    assertEquals(ScanPipeline.outcomeFor(retainedError, FormatOption.Human, baseline).exitCode, ExitCodes.Clean)

  test("aggregate exit matches the standalone computation and engine failure dominates"):
    val retainedOnly = List(completed(List(finding(Severity.Error, withIdentity = true))))
    assertEquals(ScanPipeline.aggregateExit(retainedOnly, baseline), ExitCodes.Clean)
    val withNew = retainedOnly :+ completed(List(finding(Severity.Error, withIdentity = false)))
    assertEquals(ScanPipeline.aggregateExit(withNew, baseline), ExitCodes.FindingsAtError)
    val demoted = completed(List(finding(Severity.Warning, withIdentity = false)))
    val failed =
      EngineScanResult(Nil, List("engine unavailable"), ScanOutcomeClass.EngineUnavailable, ExitCodes.EngineUnavailable)
    assertEquals(ScanPipeline.aggregateExit(List(demoted, failed), baseline), ExitCodes.EngineUnavailable)
    assertEquals(ScanPipeline.aggregateExit(Nil, baseline), ExitCodes.Clean)

  test("resolve loads the baseline read-only and rejects malformed ledger bytes"):
    val root = Files.createTempDirectory("fbr-pipeline-")
    try
      Files.createDirectory(root.resolve(".git"))
      val ledger  = root.resolve(ScanPipeline.projectLedgerFileName)
      val encoded = RatchetLedgerCodec.encode(baseline)
      Files.writeString(ledger, encoded)
      ScanPipeline.resolve(root) match
        case Result.Success(resolved) =>
          assertEquals(resolved.baseline, baseline)
          assertEquals(resolved.repoRoot, root)
        case Result.Failure(error) =>
          fail(s"expected successful resolve, got ${error.render}")
      assertEquals(Files.readString(ledger), encoded)
      Files.writeString(ledger, "not a ledger\n")
      ScanPipeline.resolve(root) match
        case Result.Success(_) =>
          fail("malformed ledger must fail resolution before any engine runs")
        case Result.Failure(error) =>
          assert(error.render.contains(ledger.toString), error.render)
          assertEquals(ScanPipeline.failureOutcome(error).exitCode, ExitCodes.Usage)
    finally deleteTree(root)
    end try

  test("resolve without a ledger file yields the empty baseline"):
    val root = Files.createTempDirectory("fbr-pipeline-empty-")
    try
      Files.createDirectory(root.resolve(".git"))
      ScanPipeline.resolve(root) match
        case Result.Success(resolved) =>
          assertEquals(resolved.baseline, IdentitySet.empty)
        case Result.Failure(error) =>
          fail(s"expected successful resolve, got ${error.render}")
    finally deleteTree(root)

  private def deleteTree(root: Path): Unit =
    val stream = Files.walk(root)
    try
      stream.sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_))
    finally
      stream.close()
end ScanPipelineSuite
