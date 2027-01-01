package fbrgates.cli

import com.mylocal.errorprone.ErrorProneSemanticKey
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

  private def assessWithTerms(
      results: List[(EngineId, EngineScanResult)],
      plan: ProjectPlan,
      baselinePresent: Boolean,
      baseline: IdentitySet,
      enrollTerms: List[EnrollTerm]
  ): CensusAssessment =
    CensusAssessment.assess(
      results,
      plan,
      baselinePresent,
      baseline,
      JavaLintKeyProviders.capabilities ++ ShapeIdentityAdapter.capabilities ++ ErrorProneSemanticKey.capability,
      enrollTerms
    )

  private def containerIdentity(subcheck: String, variable: String): SemanticIdentity =
    SemanticIdentity(
      EngineId.JavaLint,
      "container-type-postfix-naming",
      ":adhoc",
      List(KeyComponent("subcheck", subcheck), KeyComponent("variable", variable))
    )

  private def rawViewIdentity(typeName: String): SemanticIdentity =
    SemanticIdentity(
      EngineId.AstGrep,
      "shape-webservice-forbid-raw-view-message-body",
      "backend/probe-interface",
      List(KeyComponent("position", "return"), KeyComponent("type", typeName))
    )

  test("enrollment terms parse engine rule and optional subcheck segments"):
    EnrollTerm.parseAll(
      List(
        "java-lint:container-type-postfix-naming:optional",
        "ast-grep:shape-webservice-must-be-under-api-package",
        "java-lint:webservice-shared-response-declaration",
        "java-lint:container-type-postfix-naming:optional"
      )
    ) match
      case Result.Success(terms) =>
        assertEquals(terms.size, 4)
        assertEquals(terms.head.subcheck, Present("optional"))
        assertEquals(terms(1).subcheck, Absent)
        assertEquals(terms(2).ruleId, "webservice-shared-response-declaration")
        assertEquals(terms(3).subcheck, Present("optional"))
      case Result.Failure(error) => fail(error.message)

  test("invalid enrollment terms are rejected naming the term"):
    val invalid = List(
      "bogus:rule",
      "java-lint:",
      "java-lint:rule:",
      "java-lint:rule:optional:extra",
      "java-lint"
    )
    invalid.foreach { term =>
      EnrollTerm.parseTerm(term) match
        case Result.Failure(error) =>
          assert(error.message.contains(term), s"term $term must be named: ${error.message}")
        case Result.Success(_) => fail(s"term '$term' must be rejected")
    }

  test("ledger run rejects an invalid --enroll term with exit 2 before any scan"):
    val outcome = TestRuntime.runAsync(LedgerCommand.run(List("census", "--enroll", "bogus:rule")))
    assertEquals(outcome.exitCode, ExitCodes.Usage)
    assert(outcome.stderr.head.contains("bogus:rule"), outcome.stderr.mkString("; "))
    val inline = TestRuntime.runAsync(LedgerCommand.run(List("census", "--enroll=java-lint:")))
    assertEquals(inline.exitCode, ExitCodes.Usage)
    assert(inline.stderr.head.contains("java-lint:"), inline.stderr.mkString("; "))

  test("absent --enroll keeps every stable identity enrollable (default behavior unchanged)"):
    val optional = containerIdentity("optional", "cacheOpt")
    val map      = containerIdentity("map", "errorsMap")
    val service  = jlIdentity("OrderWorker")
    val rawView  = rawViewIdentity("OrderView")
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(List(finding(rawView)))),
        (
          EngineId.JavaLint,
          completed(List(finding(optional), finding(map), finding(service)))
        ),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = Nil
    )
    assert(assessment.isComplete, assessment.reasons.mkString("; "))
    assertEquals(assessment.censusIdentities.entries.size, 4)

  test("allowlist terms keep only matching engine rule and subcheck identities"):
    val optional   = containerIdentity("optional", "cacheOpt")
    val map        = containerIdentity("map", "errorsMap")
    val collection = containerIdentity("collection", "values")
    val service    = jlIdentity("OrderWorker")
    val rawView    = rawViewIdentity("OrderView")
    val terms = EnrollTerm
      .parseAll(
        List(
          "java-lint:container-type-postfix-naming:optional",
          "java-lint:container-type-postfix-naming:map",
          "java-lint:webservice-shared-response-declaration",
          "ast-grep:shape-webservice-forbid-raw-view-message-body"
        )
      )
      .getOrElse(fail("terms must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(List(finding(rawView)))),
        (
          EngineId.JavaLint,
          completed(List(finding(optional), finding(map), finding(collection), finding(service)))
        ),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    assert(assessment.isComplete, assessment.reasons.mkString("; "))
    assertEquals(assessment.censusIdentities.entries, List(rawView, map, optional))

  test("a subcheck term does not admit other subchecks of the same rule"):
    val optional   = containerIdentity("optional", "cacheOpt")
    val collection = containerIdentity("collection", "values")
    val terms = EnrollTerm
      .parseAll(List("java-lint:container-type-postfix-naming:optional"))
      .getOrElse(fail("terms must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(optional), finding(collection)))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    assertEquals(assessment.censusIdentities.entries, List(optional))

  test("a rule term without subcheck admits every subcheck of that rule"):
    val optional   = containerIdentity("optional", "cacheOpt")
    val map        = containerIdentity("map", "errorsMap")
    val collection = containerIdentity("collection", "values")
    val terms = EnrollTerm
      .parseAll(List("java-lint:container-type-postfix-naming"))
      .getOrElse(fail("terms must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (
          EngineId.JavaLint,
          completed(List(finding(optional), finding(map), finding(collection)))
        ),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    assertEquals(assessment.censusIdentities.entries.size, 3)

  test("subcheck terms match only identities that carry a subcheck component"):
    val withoutSubcheck = SemanticIdentity(
      EngineId.JavaLint,
      "container-type-postfix-naming",
      ":adhoc",
      List(KeyComponent("variable", "bare"))
    )
    val optional = containerIdentity("optional", "cacheOpt")
    val terms = EnrollTerm
      .parseAll(List("java-lint:container-type-postfix-naming:optional"))
      .getOrElse(fail("terms must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(withoutSubcheck), finding(optional)))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    assertEquals(assessment.censusIdentities.entries, List(optional))

  test("filtered exclusion does not create completeness reasons or weaken error-prone gating"):
    val collection = containerIdentity("collection", "values")
    val service    = jlIdentity("OrderWorker")
    val terms = EnrollTerm
      .parseAll(List("java-lint:container-type-postfix-naming:optional"))
      .getOrElse(fail("terms must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(finding(collection), finding(service)))),
        (EngineId.ErrorProne, completed(List(finding(epHeuristicIdentity))))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    // #063 ruling: gated EP presence no longer blocks completeness by itself.
    assert(assessment.isComplete)
    assertEquals(assessment.censusIdentities.entries, Nil)
    assertEquals(assessment.gated, List(epHeuristicIdentity))
    assertEquals(assessment.reasons, Nil)
    assert(!assessment.reasons.exists(_.contains("service-owner")))

  test("first enrollment with terms enrolls exactly the filtered set"):
    val optional = containerIdentity("optional", "cacheOpt")
    val filtered = IdentitySet.withSorted(List(optional))
    val proposal = LedgerProposal.proposal(false, IdentitySet.empty, filtered)
    assertEquals(proposal.entries, List(optional))
    assertEquals(LedgerProposal.diff(IdentitySet.empty, filtered, proposal).added, List(optional))

  test("with-baseline proposal remains prune-only under a filtered census"):
    val optional   = containerIdentity("optional", "cacheOpt")
    val collection = containerIdentity("collection", "values")
    val baseline   = IdentitySet.withSorted(List(optional, collection))
    val filtered   = IdentitySet.withSorted(List(optional))
    val proposal   = LedgerProposal.proposal(true, baseline, filtered)
    assertEquals(proposal.entries, List(optional))
    val diff = LedgerProposal.diff(baseline, filtered, proposal)
    assertEquals(diff.added, Nil)
    assertEquals(diff.removed, List(collection))

  test("verify with a filtered census treats filtered-out entries as stale"):
    val optional   = containerIdentity("optional", "cacheOpt")
    val collection = containerIdentity("collection", "values")
    val current    = IdentitySet.withSorted(List(optional, collection))
    val filtered   = IdentitySet.withSorted(List(optional))
    LedgerProposal.verify(current, current, filtered) match
      case VerifyVerdict.Violations(additions, stale) =>
        assertEquals(additions, Nil)
        assertEquals(stale, List(collection))
      case other => fail(s"expected violations, got $other")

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

  test("explicit enroll-new admits only term-matching additions to a baseline"):
    val term      = EnrollTerm(EngineId.JavaLint, "service-owner-naming-grammar", Absent)
    val otherTerm = EnrollTerm(EngineId.JavaLint, "no-such-rule", Absent)
    val proposal  = LedgerProposal.proposal(true, setB, setBC, enrollNew = true, enrollTerms = List(term))
    assertEquals(proposal.entries.toSet, Set(identityB, identityC))
    val diff = LedgerProposal.diff(setB, setBC, proposal)
    assertEquals(diff.added, List(identityC))
    assertEquals(diff.removed, Nil)
    val noMatch = LedgerProposal.proposal(true, setB, setBC, enrollNew = true, enrollTerms = List(otherTerm))
    assertEquals(noMatch.entries, List(identityB))
    val noTerms = LedgerProposal.proposal(true, setB, setBC, enrollNew = true, enrollTerms = Nil)
    assertEquals(noTerms.entries, List(identityB))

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

  test("an error-prone enroll term cannot admit a gated heuristic identity into the census"):
    val terms = EnrollTerm
      .parseAll(List("error-prone:NO_IMPERATIVE_FOR_LOOPS"))
      .getOrElse(fail("term must parse"))
    val assessment = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.ErrorProne, completed(List(finding(epHeuristicIdentity))))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      enrollTerms = terms
    )
    // The gate runs before the enrollment filter: a term matching a gated identity
    // cannot admit it. #051 never-enroll law and the #063 completeness ruling both hold.
    assert(assessment.isComplete)
    assertEquals(assessment.censusIdentities.entries, Nil)
    assertEquals(assessment.gated, List(epHeuristicIdentity))
    assertEquals(assessment.reasons, Nil)

  private val epPlacementIdentity: SemanticIdentity =
    SemanticIdentity(
      EngineId.ErrorProne,
      "no-misplaced-owned-exception",
      ":backend:fixtures",
      List(KeyComponent("type", "app.probe.TopLevelException"), KeyComponent("obligation", "placement"))
    )

  private val epErrorCodeIdentity: SemanticIdentity =
    SemanticIdentity(
      EngineId.ErrorProne,
      "no-owned-exception-without-errorcode",
      ":backend:fixtures",
      List(KeyComponent("type", "app.probe.TopLevelException"), KeyComponent("obligation", "errorcode"))
    )

  test("owned-exception identities enroll with Stable capability while heuristic stays gated"):
    val terms = EnrollTerm
      .parseAll(
        List(
          "error-prone:no-misplaced-owned-exception",
          "error-prone:no-owned-exception-without-errorcode",
          "error-prone:NO_IMPERATIVE_FOR_LOOPS"
        )
      )
      .getOrElse(fail("terms must parse"))
    val results = List(
      (EngineId.AstGrep, completed(Nil)),
      (
        EngineId.ErrorProne,
        completed(List(finding(epPlacementIdentity), finding(epErrorCodeIdentity), finding(epHeuristicIdentity)))
      )
    )
    val assessment = assessWithTerms(results, planWithServiceEnabled(true), false, IdentitySet.empty, terms)
    assert(assessment.isComplete, assessment.reasons.mkString("; "))
    assertEquals(assessment.censusIdentities.entries.toSet, Set(epPlacementIdentity, epErrorCodeIdentity))
    assertEquals(assessment.gated, List(epHeuristicIdentity))
    assertEquals(assessment.unenrollable, Nil)
    assertEquals(assessment.reasons, Nil)
    val defaultTerms = assessWithTerms(results, planWithServiceEnabled(true), false, IdentitySet.empty, Nil)
    assertEquals(defaultTerms.censusIdentities.entries.toSet, Set(epPlacementIdentity, epErrorCodeIdentity))
    assertEquals(defaultTerms.gated, List(epHeuristicIdentity))

  test("warning-kind diagnostics do not block completeness while error-kind diagnostics do"):
    val warningOnly = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (
          EngineId.JavaLint,
          EngineScanResult(
            List(finding(identityB)),
            List("warning: non-varargs call of varargs method with inexact argument type"),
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
    assert(warningOnly.isComplete)
    assert(warningOnly.reasons.isEmpty)
    val errorStillBlocks = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (
          EngineId.JavaLint,
          EngineScanResult(
            List(finding(identityB)),
            List(
              "warning: non-varargs call of varargs method with inexact argument type",
              "error: parse failed"
            ),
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
    assert(!errorStillBlocks.isComplete)
    assert(errorStillBlocks.reasons.exists(_.contains("error diagnostic")))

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
    // #063 ruling (docs 9a54062): gated EP heuristic identities are never enrolled
    // (#051 law intact) but their presence alone no longer makes the census incomplete
    // when everything else is clean; they stay reported in the gated list.
    assert(assessment.isComplete)
    assertEquals(assessment.gated, List(epHeuristicIdentity))
    assertEquals(assessment.censusIdentities.entries, List(identityB))
    assertEquals(assessment.reasons, Nil)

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

  test("deterministic-schema-style Absent identities never block completeness and Stable arms enroll by subcheck term"):
    val absentFinding =
      Finding(
        file = "src/SchemaProbe.java",
        line = 3,
        span = Absent,
        rule = "deterministic-schema-style",
        severity = Severity.Error,
        engine = EngineId.JavaLint,
        message = "probe",
        witness = "probe@deterministic-schema-style",
        semanticIdentity = Absent
      )
    def schemaIdentity(subcheck: String, fieldName: String): SemanticIdentity =
      SemanticIdentity(
        EngineId.JavaLint,
        "deterministic-schema-style",
        ":adhoc",
        List(
          KeyComponent("field", fieldName),
          KeyComponent("subcheck", subcheck),
          KeyComponent("type", "app.fixture.api.SchemaProbe")
        )
      )
    val arms = List(
      schemaIdentity("01-e-java", "createdAt"),
      schemaIdentity("01-e-serialized", "createdAt"),
      schemaIdentity("01-f-tail", "displayName"),
      schemaIdentity("01-f-ordering", "updatedBy")
    )
    val absentOnly = assess(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(List(absentFinding))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty
    )
    assert(absentOnly.isComplete, absentOnly.reasons.mkString("; "))
    assertEquals(absentOnly.reasons, Nil)
    assertEquals(absentOnly.censusIdentities.entries, Nil)
    val terms = List("01-e-java", "01-e-serialized", "01-f-tail", "01-f-ordering").map(subcheck =>
      EnrollTerm(EngineId.JavaLint, "deterministic-schema-style", Present(subcheck))
    )
    val enrolled = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(absentFinding :: arms.map(finding))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      terms
    )
    assert(enrolled.isComplete, enrolled.reasons.mkString("; "))
    assertEquals(enrolled.censusIdentities.entries.toSet, arms.toSet)
    val tailOnly = assessWithTerms(
      List(
        (EngineId.AstGrep, completed(Nil)),
        (EngineId.JavaLint, completed(arms.map(finding))),
        (EngineId.ErrorProne, completed(Nil))
      ),
      planWithServiceEnabled(true),
      baselinePresent = false,
      baseline = IdentitySet.empty,
      List(EnrollTerm(EngineId.JavaLint, "deterministic-schema-style", Present("01-f-tail")))
    )
    assertEquals(tailOnly.censusIdentities.entries, List(schemaIdentity("01-f-tail", "displayName")))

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
