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

  private def endpointIdentityFromSource(source: String): SemanticIdentity =
    val lines = source.split("\n", -1).toList
    val iface = lines
      .flatMap(line => "interface\\s+(\\w+)".r.findFirstMatchIn(line).map(_.group(1)))
      .headOption
      .getOrElse(fail("fixture source declares no interface"))
    val methodLine = lines.find(_.contains("@GetMapping"))
    val method =
      kyo.Maybe
        .fromOption(methodLine)
        .flatMap(line =>
          kyo.Maybe.fromOption(raw"@GetMapping\(\"([^\"]+)\"\)".r.findFirstMatchIn(line).map(_.group(1)))
        ) match
        case Present(route) => route
        case Absent         => fail("fixture source declares no @GetMapping route")
    val returnLine = lines.find(_.contains("ResponseEntity<"))
    val response =
      kyo.Maybe
        .fromOption(returnLine)
        .flatMap(line =>
          kyo.Maybe.fromOption("ResponseEntity<([A-Za-z0-9_]+)>".r.findFirstMatchIn(line).map(_.group(1)))
        ) match
        case Present(name) => name
        case Absent        => fail("fixture source declares no ResponseEntity return")
    SemanticIdentity(
      engine = EngineId.JavaLint,
      ruleId = responseRule,
      module = "orders-interface",
      components = List(
        KeyComponent("interface", iface),
        KeyComponent("method", "GET"),
        KeyComponent("route", method),
        KeyComponent("response", response)
      )
    )
  end endpointIdentityFromSource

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
  private val identityD = endpointIdentity("TrackingApi", "GET", "/tracking/{id}", "OrderResponse")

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

  test("S1-multi: B={A,B}, C={A,C,D} reports exactly C and D as new"):
    val baseline   = setOf(List(identityA, identityB))
    val current    = setOf(List(identityA, identityC, identityD))
    val comparison = RatchetComparison.compare(current, baseline, CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, List(identityC, identityD))
    assertEquals(comparison.retained, List(identityA))
    assertEquals(comparison.resolvedCandidates, List(identityB))
    assert(!IdentityEnrollment.allowsNew(comparison))

  test("S2: line movement preserves identity (independent source texts)"):
    val beforeMove =
      """package app.api;

public interface OrderApi {
    @GetMapping("/orders/{id}")
    ResponseEntity<OrderResponse> getOrder(long id);
}
"""
    val afterMove =
      """package app.api;

// Orders read API.
// The construct below moved down; its semantic identity must not.

public interface OrderApi {

    // Returns one order.
    @GetMapping("/orders/{id}")
    ResponseEntity<OrderResponse> getOrder(long id);
}
"""
    val baselineIdentity = endpointIdentityFromSource(beforeMove)
    val currentIdentity  = endpointIdentityFromSource(afterMove)
    assertEquals(currentIdentity, baselineIdentity)
    val baseline   = setOf(List(baselineIdentity))
    val current    = setOf(List(currentIdentity))
    val comparison = RatchetComparison.compare(current, baseline, CensusCompleteness.Complete)
    assertEquals(comparison.newIdentities, Nil)
    assertEquals(comparison.retained, List(baselineIdentity))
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
    val mismatched = identityB.copy(module = "other")
    val shadowed = IdentityEnrollment.enroll(
      EnrollableFinding(
        EngineId.JavaLint,
        responseRule,
        "orders-interface",
        Present(mismatched)
      ),
      Map((EngineId.JavaLint, responseRule) -> KeyCapability.Stable)
    )
    assertEquals(shadowed, Result.fail(EnrollmentError.AmbiguousIdentity(mismatched)))

  test("lexical scope: same-named variable in distinct scopes enrolls distinctly"):
    val variableRule = "no-single-letter-semantic-local"
    def variableIdentity(owner: String): SemanticIdentity =
      SemanticIdentity(
        EngineId.JavaLint,
        variableRule,
        "app",
        List(KeyComponent("owner", owner), KeyComponent("variable", "x"))
      )
    val methodA = variableIdentity("OrderService#load")
    val methodB = variableIdentity("OrderService#save")
    assertNotEquals(methodA, methodB)
    val capabilities = Map((EngineId.JavaLint, variableRule) -> KeyCapability.Stable)
    val enrolled = IdentityEnrollment.enrollAll(
      List(
        EnrollableFinding(EngineId.JavaLint, variableRule, "app", Present(methodA)),
        EnrollableFinding(EngineId.JavaLint, variableRule, "app", Present(methodB))
      ),
      capabilities
    )
    enrolled match
      case Result.Success(set) =>
        assertEquals(set.entries.toSet, Set(methodA, methodB))
        assertEquals(set.entries.size, 2)
      case other => fail(s"expected Success, got $other")
    val colliding = IdentityEnrollment.enrollAll(
      List(
        EnrollableFinding(EngineId.JavaLint, variableRule, "app", Present(methodA)),
        EnrollableFinding(EngineId.JavaLint, variableRule, "app", Present(methodA))
      ),
      capabilities
    )
    assertEquals(colliding, Result.fail(EnrollmentError.AmbiguousIdentity(methodA)))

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
