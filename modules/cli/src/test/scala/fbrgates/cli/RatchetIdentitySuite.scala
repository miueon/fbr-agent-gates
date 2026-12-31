package fbrgates.cli

import fbrgates.rules.{
  CensusCompleteness,
  EngineId,
  EnrollableFinding,
  EnrollmentError,
  IdentityEnrollment,
  IdentitySet,
  KeyCapability,
  KeyComponent,
  LedgerCodecError,
  RatchetComparison,
  RatchetLedgerCodec,
  SemanticIdentity
}
import kyo.{Absent, Present, Result}

class RatchetIdentitySuite extends munit.FunSuite:

  private val responseRule = "shared-response-declaration"

  private def endpointIdentity(
      iface: String,
      method: String,
      route: String,
      response: String
  ): SemanticIdentity =
    SemanticIdentity(
      engine = EngineId.JavaLint,
      ruleId = responseRule,
      module = "orders-interface",
      components = List(
        KeyComponent("interface", iface),
        KeyComponent("method", method),
        KeyComponent("route", route),
        KeyComponent("response", response)
      )
    )

  private val identityA = endpointIdentity("OrderApi", "GET", "/orders/{id}", "OrderResponse")
  private val identityB = endpointIdentity("BillingApi", "GET", "/invoices/{id}", "OrderResponse")
  private val identityC = endpointIdentity("ShippingApi", "GET", "/shipments/{id}", "OrderResponse")

  private def setOf(entries: List[SemanticIdentity]): IdentitySet =
    IdentitySet.fromList(entries) match
      case Result.Success(value)   => value
      case Result.Failure(error)   => fail(error.message)
      case Result.Panic(throwable) => fail(throwable.getMessage)

  test("S1: A/B share R, replacing B with C blocks C at equal count"):
    val baseline   = setOf(List(identityA, identityB))
    val current    = setOf(List(identityA, identityC))
    val comparison = RatchetComparison.compare(current, baseline, CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, List(identityC))
    assertEquals(comparison.retained, List(identityA))
    assertEquals(comparison.resolvedCandidates, List(identityB))
    // canonical order is BillingApi < OrderApi < ShippingApi by interface component
    assert(!IdentityEnrollment.allowsNew(comparison))

  test("S2: line movement preserves identity"):
    val moved      = endpointIdentity("OrderApi", "GET", "/orders/{id}", "OrderResponse")
    val baseline   = setOf(List(moved))
    val current    = setOf(List(moved))
    val comparison = RatchetComparison.compare(current, baseline, CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, Nil)
    assertEquals(comparison.retained, List(moved))
    assertEquals(comparison.resolvedCandidates, Nil)
    assert(IdentityEnrollment.allowsNew(comparison))

  test("S3: removal retires pair only after complete census"):
    val baseline     = setOf(List(identityA, identityB))
    val currentAOnly = setOf(List(identityA))
    val complete     = RatchetComparison.compare(currentAOnly, baseline, CensusCompleteness.Complete)
    assertEquals(complete.resolvedCandidates, List(identityB))
    val incomplete = RatchetComparison.compare(currentAOnly, baseline, CensusCompleteness.Incomplete)
    assertEquals(incomplete.resolvedCandidates, Nil)
    val empty         = setOf(Nil)
    val emptyComplete = RatchetComparison.compare(empty, baseline, CensusCompleteness.Complete)
    assertEquals(emptyComplete.resolvedCandidates.size, 2)
    assertEquals(emptyComplete.newIdentities, Nil)

  test("Gate: removing the discriminator breaks the collision test"):
    def withoutRoute(identity: SemanticIdentity): SemanticIdentity =
      SemanticIdentity(
        identity.engine,
        identity.ruleId,
        identity.module,
        identity.components.filterNot(_.name == "route")
      )
    val routeB = endpointIdentity("OrderApi", "GET", "/orders/{id}", "OrderResponse")
    val routeC = endpointIdentity("OrderApi", "GET", "/orders/{id}/detail", "OrderResponse")
    assertNotEquals(routeB, routeC)
    val collapsedB = withoutRoute(routeB)
    val collapsedC = withoutRoute(routeC)
    assertEquals(collapsedB, collapsedC)
    val capabilities = Map((EngineId.JavaLint, responseRule) -> KeyCapability.Stable)
    val enrollment = IdentityEnrollment.enrollAll(
      List(
        EnrollableFinding(EngineId.JavaLint, responseRule, "orders-interface", Present(collapsedB)),
        EnrollableFinding(EngineId.JavaLint, responseRule, "orders-interface", Present(collapsedC))
      ),
      capabilities
    )
    assertEquals(enrollment, Result.fail(EnrollmentError.AmbiguousIdentity(collapsedB)))
    val distinct = IdentityEnrollment.enrollAll(
      List(
        EnrollableFinding(EngineId.JavaLint, responseRule, "orders-interface", Present(routeB)),
        EnrollableFinding(EngineId.JavaLint, responseRule, "orders-interface", Present(routeC))
      ),
      capabilities
    )
    distinct match
      case Result.Success(_) => ()
      case other             => fail(s"expected Success, got $other")

  test("S4: same rule name in two engines never matches"):
    val javaIdentity = SemanticIdentity(
      EngineId.JavaLint,
      "no-boolean-flag-state",
      "mod",
      List(KeyComponent("decl", "Foo"))
    )
    val proneIdentity = SemanticIdentity(
      EngineId.ErrorProne,
      "no-boolean-flag-state",
      "mod",
      List(KeyComponent("decl", "Foo"))
    )
    val baseline   = setOf(List(javaIdentity))
    val current    = setOf(List(proneIdentity))
    val comparison = RatchetComparison.compare(current, baseline, CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, List(proneIdentity))
    assertEquals(comparison.retained, Nil)
    assertEquals(comparison.resolvedCandidates, List(javaIdentity))

  test("S5: shadowing collision and duplicate identity rejected"):
    val duplicate = IdentitySet.fromList(List(identityA, identityA))
    assertEquals(duplicate, Result.fail(EnrollmentError.DuplicateIdentity(identityA)))
    val shadowed = IdentityEnrollment.enroll(
      EnrollableFinding(
        EngineId.JavaLint,
        responseRule,
        "orders-interface",
        Present(identityB.copy(module = "other"))
      ),
      Map((EngineId.JavaLint, responseRule) -> KeyCapability.Stable)
    )
    shadowed match
      case Result.Failure(_) => ()
      case other             => fail(s"expected Failure, got $other")

  test("S6: detector without stable provider is unenrollable"):
    val unstable = IdentityEnrollment.enroll(
      EnrollableFinding(
        EngineId.AstGrep,
        "weak-rule",
        "mod",
        Present(SemanticIdentity(EngineId.AstGrep, "weak-rule", "mod", List(KeyComponent("k", "v"))))
      ),
      Map((EngineId.AstGrep, "weak-rule") -> KeyCapability.Unstable)
    )
    assertEquals(unstable, Result.fail(EnrollmentError.UnenrollableDetector(EngineId.AstGrep, "weak-rule")))
    val missing = IdentityEnrollment.enroll(
      EnrollableFinding(EngineId.AstGrep, "weak-rule", "mod", Absent),
      Map((EngineId.AstGrep, "weak-rule") -> KeyCapability.Stable)
    )
    assertEquals(missing, Result.fail(EnrollmentError.MissingIdentity(EngineId.AstGrep, "weak-rule", "mod")))

  test("S7: version and shape rejection, deterministic serialization"):
    val set     = setOf(List(identityB, identityA))
    val encoded = RatchetLedgerCodec.encode(set)
    val decoded = RatchetLedgerCodec.decode(encoded)
    assertEquals(decoded, Result.succeed(set))
    assertEquals(RatchetLedgerCodec.encode(set), encoded)
    val wrongVersion = encoded.replace("fbr-gates.project-ledger/v2", "fbr-gates.project-ledger/v1")
    assertEquals(
      RatchetLedgerCodec.decode(wrongVersion),
      Result.fail(LedgerCodecError.UnsupportedVersion("fbr-gates.project-ledger/v1"))
    )
    val lines         = encoded.stripSuffix("\n").split("\n").toList
    val duplicateText = (lines ++ List(lines(2))).mkString("\n") + "\n"
    RatchetLedgerCodec.decode(duplicateText) match
      case Result.Failure(LedgerCodecError.DuplicateRow(_, _)) => ()
      case other                                               => fail(s"expected DuplicateRow, got $other")
    val malformed = (lines.init ++ List("not-a-ledger-row")).mkString("\n") + "\n"
    RatchetLedgerCodec.decode(malformed) match
      case Result.Failure(LedgerCodecError.MalformedLine(_, _)) => ()
      case other                                                => fail(s"expected MalformedLine, got $other")
    val reordered = (lines.head :: lines(1) :: lines(3) :: lines(2) :: Nil).mkString("\n") + "\n"
    RatchetLedgerCodec.decode(reordered) match
      case Result.Failure(LedgerCodecError.MalformedLine(_, _)) => ()
      case other => fail(s"expected canonical-order MalformedLine, got $other")

  test("codec: empty ledger round-trips"):
    val empty = setOf(Nil)
    assertEquals(RatchetLedgerCodec.decode(RatchetLedgerCodec.encode(empty)), Result.succeed(empty))
end RatchetIdentitySuite
