package fbrgates.cli

import com.mylocal.linter.JavaLintKeyProviders
import com.mylocal.tooling.RepoMetadata
import fbrgates.cli.LedgerScopeError
import fbrgates.rules.{EngineId, IdentitySet, KeyComponent, RatchetLedgerCodec, SemanticIdentity, Severity}
import kyo.{Absent, Present, Result}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class LedgerCensusSuite extends munit.FunSuite:

  private def jlIdentity(typeName: String): SemanticIdentity =
    SemanticIdentity(
      EngineId.JavaLint,
      "service-owner-naming-grammar",
      ":adhoc",
      List(
        KeyComponent("type", typeName),
        KeyComponent("subcheck", "static-namespace-missing-postfix"),
        KeyComponent("package", "app.fixture.service")
      )
    )

  private val epHeuristicIdentity: SemanticIdentity =
    SemanticIdentity(
      EngineId.ErrorProne,
      "NO_IMPERATIVE_FOR_LOOPS",
      ":backend:fixtures",
      List(KeyComponent("method", "greet"), KeyComponent("ordinal", "1"))
    )

  private def finding(identity: SemanticIdentity): Finding =
    Finding(
      file = "src/OrderWorker.java",
      line = 3,
      span = Absent,
      rule = identity.ruleId,
      severity = Severity.Error,
      engine = identity.engine,
      message = "probe",
      witness = "probe@" + identity.ruleId,
      semanticIdentity = Present(identity)
    )

  private def completed(findings: List[Finding]): EngineScanResult =
    EngineScanResult(findings, Nil, ScanOutcomeClass.Completed, ExitCodes.Clean)

  private def planWithServiceEnabled(enabled: Boolean): ProjectPlan =
    ProjectPlan(
      Absent,
      Map(
        (EngineId.JavaLint, "service-owner-naming-grammar") -> ResolvedRule(
          EngineId.JavaLint,
          "service-owner-naming-grammar",
          enabled,
          Severity.Error,
          Nil,
          Nil,
          Map.empty
        )
      )
    )

  private def assess(
      results: List[(EngineId, EngineScanResult)],
      plan: ProjectPlan,
      baselinePresent: Boolean,
      baseline: IdentitySet
  ): CensusAssessment =
    CensusAssessment.assess(results, plan, baselinePresent, baseline, JavaLintKeyProviders.capabilities)

  private val identityB: SemanticIdentity = jlIdentity("BravoWorker")
  private val identityC: SemanticIdentity = jlIdentity("CharlieWorker")
  private val setB: IdentitySet           = IdentitySet.withSorted(List(identityB))
  private val setBC: IdentitySet          = IdentitySet.withSorted(List(identityB, identityC))

  test("census capability map registers no Error Prone enrollment (heuristic gate is data-level)"):
    assert(!JavaLintKeyProviders.capabilities.keys.exists(_._1 == EngineId.ErrorProne))

  test("complete census over completed engines enrolls stable identities"):
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(identityB)))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty
    )
    assert(assessment.isComplete, assessment.reasons.mkString("; "))
    assertEquals(assessment.censusIdentities.entries, List(identityB))

  test("first enrollment proposal is the census; repeat proposal is the same set"):
    val proposal = LedgerProposal.proposal(false, IdentitySet.empty, setBC)
    assertEquals(proposal.entries, setBC.entries)
    val again = LedgerProposal.proposal(true, proposal, setBC)
    assertEquals(again.entries, proposal.entries)
    val diff = LedgerProposal.diff(IdentitySet.empty, setBC, proposal)
    assertEquals(diff.added, setBC.entries)
    assertEquals(diff.removed, Nil)

  test("with a baseline the proposal only prunes, never enrolls additions"):
    val proposal = LedgerProposal.proposal(true, setB, setBC)
    assertEquals(proposal.entries, List(identityB))
    val diff = LedgerProposal.diff(setB, setBC, proposal)
    assertEquals(diff.added, Nil)
    assertEquals(diff.retained, List(identityB))

  test("resolved baseline entries are proposed for removal after a complete census"):
    val proposal = LedgerProposal.proposal(true, setBC, setB)
    assertEquals(proposal.entries, List(identityB))
    val diff = LedgerProposal.diff(setBC, setB, proposal)
    assertEquals(diff.removed, List(identityC))

  test("equal-count swap fails verify even when the new identity has a matching finding"):
    val verdict = LedgerProposal.verify(
      IdentitySet.withSorted(List(identityC)),
      setB,
      setBC
    )
    verdict match
      case VerifyVerdict.Violations(additions, stale) =>
        assertEquals(additions, List(identityC))
        assertEquals(stale, Nil)
      case other => fail(s"expected violations, got $other")

  test("stale entries fail verify until pruned"):
    val verdict = LedgerProposal.verify(setBC, setBC, setB)
    verdict match
      case VerifyVerdict.Violations(additions, stale) =>
        assertEquals(additions, Nil)
        assertEquals(stale, List(identityC))
      case other => fail(s"expected violations, got $other")

  test("verify passes when current is within both prior and census"):
    assertEquals(LedgerProposal.verify(setB, setBC, setBC), VerifyVerdict.Passed)

  test("unavailable engine outcome makes the census incomplete"):
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(identityB)))),
        (
          EngineId.ErrorProne,
          EngineScanResult(
            Nil,
            List("error: child policy rejected"),
            ScanOutcomeClass.EngineUnavailable,
            ExitCodes.EngineUnavailable
          )
        )
      ),
      planWithServiceEnabled(true),
      baselinePresent = true,
      baseline = setB
    )
    assert(!assessment.isComplete)
    assert(assessment.reasons.exists(_.contains("error-prone did not complete")), assessment.reasons.mkString("; "))

  test("error diagnostics on a completed result make the census incomplete"):
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (
          EngineId.JavaLint,
          EngineScanResult(
            List(finding(identityB)),
            List("error: parse failed"),
            ScanOutcomeClass.Completed,
            ExitCodes.Clean
          )
        ),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty
    )
    assert(!assessment.isComplete)
    assert(assessment.reasons.exists(_.contains("error diagnostic")), assessment.reasons.mkString("; "))

  test("Error Prone heuristic identities are gated explicitly and excluded from the census set"):
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(identityB)))),
        (EngineId.ErrorProne, completed(List(finding(epHeuristicIdentity))))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty
    )
    assert(!assessment.isComplete)
    assertEquals(assessment.gated, List(epHeuristicIdentity))
    assertEquals(assessment.censusIdentities.entries, List(identityB))
    assert(
      assessment.reasons.exists(_.contains("enrollment-gated")),
      assessment.reasons.mkString("; ")
    )

  test("identities without a stable capability registration are unenrollable and block completeness"):
    val unregistered = SemanticIdentity(
      EngineId.JavaLint,
      "some-unregistered-rule",
      ":adhoc",
      List(KeyComponent("type", "DeltaWorker"))
    )
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(unregistered)))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty
    )
    assert(!assessment.isComplete)
    assertEquals(assessment.unenrollable, List(unregistered))
    assertEquals(assessment.censusIdentities.entries, Nil)

  test("disabled baseline rule coverage invalidates prune completeness"):
    val assessment = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(Nil)),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(false),
      baselinePresent = true,
      baseline = setB
    )
    assert(!assessment.isComplete)
    assert(assessment.reasons.exists(_.contains("policy coverage changed")), assessment.reasons.mkString("; "))

  test("atomic writer writes exactly the expected canonical bytes"):
    withTempRoot { root =>
      val path  = root.resolve(".fbr-gates.project-ledger")
      val bytes = RatchetLedgerCodec.encode(setBC).getBytes(StandardCharsets.UTF_8)
      LedgerWriter.writeAtomically(path, setBC, bytes) match
        case Result.Success(())    => ()
        case Result.Failure(error) => fail(error.render)
      assertEquals(new String(Files.readAllBytes(path), StandardCharsets.UTF_8), RatchetLedgerCodec.encode(setBC))
    }

  test("atomic writer refuses round-trip mismatches and preserves existing bytes"):
    withTempRoot { root =>
      val path     = root.resolve(".fbr-gates.project-ledger")
      val original = RatchetLedgerCodec.encode(setB).getBytes(StandardCharsets.UTF_8)
      Files.write(path, original)
      val mismatched = RatchetLedgerCodec.encode(setBC).getBytes(StandardCharsets.UTF_8)
      LedgerWriter.writeAtomically(path, setB, mismatched) match
        case Result.Success(())                            => fail("expected round-trip refusal")
        case Result.Failure(LedgerWriteError.RoundTrip(_)) => ()
        case Result.Failure(other)                         => fail(s"unexpected error $other")
      assertEquals(Files.readAllBytes(path).toList, original.toList)
    }

  test("atomic writer failure preserves the original target"):
    withTempRoot { root =>
      val path = root.resolve("ledger-dir")
      Files.createDirectories(path)
      val keep = path.resolve("keep.txt")
      Files.writeString(keep, "original")
      val bytes = RatchetLedgerCodec.encode(setB).getBytes(StandardCharsets.UTF_8)
      LedgerWriter.writeAtomically(path, setB, bytes) match
        case Result.Success(())                        => fail("expected IO failure writing onto a directory")
        case Result.Failure(LedgerWriteError.Io(_, _)) => ()
        case Result.Failure(other)                     => fail(s"unexpected error $other")
      assertEquals(Files.readString(keep), "original")
      assert(Files.isDirectory(path))
    }

  test("scope walk includes module sources and excludes build and vcs directories"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      put("backend/src/main/java/app/A.java")
      put("backend/fixtures/src/main/java/app/B.java")
      put(".git/hooks/C.java")
      put("backend/target/generated/D.java")
      put("backend/build/E.java")
      put("notes/F.txt")
      val walked = LedgerScope.walk(root).map(path => root.relativize(path).toString)
      assertEquals(
        walked,
        List("backend/fixtures/src/main/java/app/B.java", "backend/src/main/java/app/A.java")
      )
    }

  test("scope walk excludes the root buildSrc directory as Gradle build logic"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      put("buildSrc/src/main/java/checks/LoggerWarnAndErrorMarkerCheck.java")
      put("backend/src/main/java/app/A.java")
      val walked = LedgerScope.walk(root).map(path => root.relativize(path).toString)
      assertEquals(walked, List("backend/src/main/java/app/A.java"))
    }

  test(
    "scope walk keeps java files under nested non-root buildSrc directories because only the Gradle root segment is excluded"
  ):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      put("backend/buildSrc/src/main/java/app/Nested.java")
      put("backend/src/main/java/app/A.java")
      val walked = LedgerScope.walk(root).map(path => root.relativize(path).toString)
      assertEquals(
        walked,
        List("backend/buildSrc/src/main/java/app/Nested.java", "backend/src/main/java/app/A.java")
      )
    }

  test("registered-module scope includes main dev and test source roots of registered modules"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      Files.writeString(
        root.resolve("settings.gradle.kts"),
        "rootProject.name = \"probe\"\ninclude(\":backend:service\")\ninclude(\":backend:core\")\n"
      )
      put("backend/service/src/main/java/app/Main.java")
      put("backend/service/src/dev/java/app/Dev.java")
      put("backend/service/src/test/java/app/Test.java")
      put("backend/core/src/main/java/app/Core.java")
      put("notes/outside.txt")
      val walked = registeredWalk(root)
      assertEquals(
        walked,
        List(
          "backend/core/src/main/java/app/Core.java",
          "backend/service/src/dev/java/app/Dev.java",
          "backend/service/src/main/java/app/Main.java",
          "backend/service/src/test/java/app/Test.java"
        )
      )
    }

  test("registered-module scope excludes junk and hidden trees outside registered modules"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      Files.writeString(
        root.resolve("settings.gradle.kts"),
        "rootProject.name = \"probe\"\ninclude(\":backend:service\")\n"
      )
      put("backend/service/src/main/java/app/Main.java")
      put("harness/__MACOSX/._Junk.java")
      put(".claude/tools/local/Junk.java")
      put(".taste/adapter/Junk.java")
      put("fbr-docs/tmp/Junk.java")
      put("tools/archive/old/Junk.java")
      put("buildSrc/src/main/java/checks/Junk.java")
      val walked = registeredWalk(root)
      assertEquals(walked, List("backend/service/src/main/java/app/Main.java"))
    }

  test("registered-module scope still excludes target and build directories inside a registered module"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      Files.writeString(
        root.resolve("settings.gradle.kts"),
        "rootProject.name = \"probe\"\ninclude(\":backend:service\")\n"
      )
      put("backend/service/src/main/java/app/Main.java")
      put("backend/service/src/main/java/app/target/Generated.java")
      put("backend/service/build/Out.java")
      val walked = registeredWalk(root)
      assertEquals(walked, List("backend/service/src/main/java/app/Main.java"))
    }

  test("registered-module scope fails closed when settings are missing or yield zero modules"):
    withTempRoot { root =>
      def put(relative: String): Unit =
        val target = root.resolve(relative)
        Files.createDirectories(target.getParent)
        Files.writeString(target, "class X {}")
      put("backend/service/src/main/java/app/Main.java")
      put("backend/src/main/java/app/A.java")
      val noSettings = RegisteredSourceScope.walk(RepoMetadata.load(root))
      noSettings match
        case kyo.Result.Failure(error) =>
          assertEquals(error, LedgerScopeError.UnresolvedModules(root.normalize))
          assert(error.render.contains("no registered Gradle modules resolved from settings"))
        case kyo.Result.Success(_) => fail("census scope must fail closed without registered modules")
      Files.writeString(
        root.resolve("settings.gradle.kts"),
        "rootProject.name = \"probe\"\n"
      )
      val zeroModules = RegisteredSourceScope.walk(RepoMetadata.load(root))
      zeroModules match
        case kyo.Result.Failure(error) =>
          assertEquals(error, LedgerScopeError.UnresolvedModules(root.normalize))
        case kyo.Result.Success(_) => fail("zero registered modules must fail closed, not walk the tree")
    }

  private def registeredWalk(root: Path): List[String] =
    val metadata = RepoMetadata.load(root)
    RegisteredSourceScope.walk(metadata) match
      case kyo.Result.Success(files) => files.map(path => root.relativize(path).toString)
      case kyo.Result.Failure(error) => fail(error.render)

  private def withTempRoot(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("fbr-gates-ledger-suite")
    try body(root)
    finally
      val stream = Files.walk(root)
      try
        val paths    = scala.collection.mutable.ListBuffer.empty[Path]
        val iterator = stream.iterator()
        while iterator.hasNext do paths += iterator.next()
        paths.reverse.foreach(Files.deleteIfExists(_))
      finally stream.close()
end LedgerCensusSuite
