package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Present}

import java.nio.file.{Files, Paths}

class ShapePolicySuite extends munit.FunSuite:

  private def finding(file: String, rule: String, severity: Severity, line: Int, column: Int): Finding =
    Finding(
      file = file,
      line = line,
      span = Present(SourceSpan(line, column, line, column + 1)),
      rule = rule,
      severity = severity,
      engine = EngineId.AstGrep,
      message = "probe message",
      witness = "ast-grep@0.45.3"
    )

  private def resolved(
      ruleId: String,
      isEnabled: Boolean = true,
      severity: Severity = Severity.Warning,
      include: List[String] = Nil,
      exclude: List[String] = Nil
  ): ((EngineId, String), ResolvedRule) =
    (EngineId.AstGrep, ruleId) -> ResolvedRule(
      EngineId.AstGrep,
      ruleId,
      isEnabled,
      severity,
      include,
      exclude,
      Map.empty
    )

  private def plan(rules: Map[(EngineId, String), ResolvedRule]): ProjectPlan =
    ProjectPlan(Present(Paths.get(".fbr-gates.json")), rules)

  test("promoted hint severity blocks and excluded neighbor disappears (A1)"):
    val p = plan(
      Map(
        resolved("no-single-letter-semantic-local", severity = Severity.Error) match
          case (k, v) => k -> v,
        resolved("no-while-loop", exclude = List("src/main/java/app/**")) match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Probe.java", "no-while-loop", Severity.Warning, 7, 5),
      finding("src/main/java/other/Probe.java", "no-while-loop", Severity.Warning, 7, 5)
    )
    val out = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(
      out.map(f => (f.rule, f.file, f.severity)),
      List(
        ("no-single-letter-semantic-local", "src/main/java/app/Probe.java", Severity.Error),
        ("no-while-loop", "src/main/java/other/Probe.java", Severity.Warning)
      )
    )
    assertEquals(
      FindingAggregation.exitCode(nilExitFloor, out, isEngineFailed = false),
      ExitCodes.FindingsAtError
    )

  private def nilExitFloor: Int = ExitCodes.Clean

  test("disabled rule never re-enabled by CLI selection and empty selection semantics (A2)"):
    val p = plan(
      Map(
        resolved("no-single-letter-semantic-local", isEnabled = false) match
          case (k, v) => k -> v,
        resolved("no-while-loop") match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Probe.java", "no-while-loop", Severity.Warning, 7, 5)
    )
    val cliChosen = ShapePlanFilter.applyPlan(p, Set("no-single-letter-semantic-local"), findings)
    assertEquals(cliChosen, Nil)
    val allEnabled = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(allEnabled.map(_.rule), List("no-while-loop"))

  test("include list restricts and exclusions win over includes (A1)"):
    val p = plan(
      Map(
        resolved(
          "no-single-letter-semantic-local",
          include = List("src/main/java/app/**"),
          exclude = List("src/main/java/app/Skip.java")
        ) match
          case (k, v) => k -> v
      )
    )
    val findings = List(
      finding("src/main/java/app/Kept.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/app/Skip.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9),
      finding("src/main/java/other/Out.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9)
    )
    val out = ShapePlanFilter.applyPlan(p, Set.empty, findings)
    assertEquals(out.map(_.file), List("src/main/java/app/Kept.java"))

  test("line movement preserves semantic identity and message text is excluded (A3)"):
    val before    = finding("src/main/java/app/Probe.java", "no-single-letter-semantic-local", Severity.Hint, 4, 9)
    val moved     = before.copy(line = 40, span = Present(SourceSpan(40, 9, 40, 10)), message = "reworded message")
    val keyBefore = FindingKeyProvider.keyOf(before)
    val keyMoved  = FindingKeyProvider.keyOf(moved)
    assertEquals(keyMoved, keyBefore)
    assertEquals(keyBefore.render, "ast-grep:no-single-letter-semantic-local:src/main/java/app/Probe.java@9")
    val otherColumn = before.copy(span = Present(SourceSpan(4, 13, 4, 14)))
    assert(FindingKeyProvider.keyOf(otherColumn) != keyBefore)

  test("normalization keeps repo-relative identity through decode (A4 identity)"):
    assertEquals(FindingNormalization.normalizePath("./src/main/java/app/Probe.java"), "src/main/java/app/Probe.java")
    assertEquals(
      FindingNormalization.normalizePath("src//main/./java/app/../app/Probe.java"),
      "src/main/java/app/Probe.java"
    )
    val line =
      """{"file":"./src/main/java/app/Probe.java","ruleId":"no-single-letter-semantic-local","severity":"hint","message":"m","range":{"start":{"line":3,"column":8},"end":{"line":3,"column":9}}}"""
    val decoded = AstGrepFinding.parseLine(line, "ast-grep@0.45.3")
    assert(decoded.isDefined)
    assertEquals(decoded.get.file, "src/main/java/app/Probe.java")
    assertEquals(decoded.get.rule, "no-single-letter-semantic-local")

  test("malformed native result never becomes a finding (A4 decode rejection)"):
    assertEquals(AstGrepFinding.parseLine("""{"file":""", "w"), Absent)
    assertEquals(
      AstGrepFinding.parseLine("""{"file":"src/A.java","ruleId":"","severity":"error"}""", "w"),
      Absent
    )

  test("054/056-15 identity stamps only the webservice rule and survives line moves (module + qualified type)"):
    val root = Files.createTempDirectory("fbrgates-shape-identity-")
    try
      val rel = "modules/billing-interface/src/main/java/app/billing/api/BillingWebService.java"
      val body =
        "package app.billing.order;\n\npublic interface BillingWebService {\n}\n"
      val path = root.resolve(rel)
      Files.createDirectories(path.getParent)
      Files.writeString(path, body)
      val base        = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 3, 1)
      val stampedBase = ShapeIdentityAdapter.stamp(root, List(base)).head
      val identity    = stampedBase.semanticIdentity
      assert(identity.isDefined)
      assertEquals(identity.get.module, "modules/billing-interface")
      assertEquals(
        identity.get.components.map(c => (c.name, c.value)),
        List(("type", "app.billing.order.BillingWebService"))
      )
      Files.writeString(path, "\n\n\n" + body)
      val shifted = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 6, 1)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(shifted)).head.semanticIdentity, identity)
      val other = finding(rel, "shape-client-must-be-under-client-package", Severity.Warning, 3, 1)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(other)).head.semanticIdentity, Absent)
      assertEquals(
        ShapeIdentityAdapter.capabilities.get((EngineId.AstGrep, ShapeIdentityAdapter.webServiceApiRuleId)).toList,
        List(fbrgates.rules.KeyCapability.Stable)
      )
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()
    end try

  test(
    "056-15 two WebService interfaces bind by their own spans, stable under reorder; shifted or absent span never guesses"
  ):
    val root = Files.createTempDirectory("fbrgates-shape-identity-two-")
    try
      val rel  = "modules/billing-interface/src/main/java/app/billing/order/Services.java"
      val path = root.resolve(rel)
      Files.createDirectories(path.getParent)
      val first =
        "package app.billing.order;\n\npublic interface BillingWebService {\n}\n\ninterface LegacyWebService {\n}\n"
      Files.writeString(path, first)
      val billing = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 3, 1)
      val legacy  = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 6, 1)
      val stamped = ShapeIdentityAdapter.stamp(root, List(billing, legacy))
      assertEquals(stamped(0).semanticIdentity.get.components.map(_.value), List("app.billing.order.BillingWebService"))
      assertEquals(stamped(1).semanticIdentity.get.components.map(_.value), List("app.billing.order.LegacyWebService"))
      val reordered =
        "package app.billing.order;\n\n\ninterface LegacyWebService {\n}\n\npublic interface BillingWebService {\n}\n"
      Files.writeString(path, reordered)
      val legacyMoved  = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 4, 1)
      val billingMoved = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 7, 1)
      assertEquals(
        ShapeIdentityAdapter.stamp(root, List(billingMoved, legacyMoved)).map(_.semanticIdentity),
        stamped.map(_.semanticIdentity)
      )
      Files.writeString(path, first)
      val shiftedSpan = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 4, 1)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(shiftedSpan)).head.semanticIdentity, Absent)
      val lateColumn = finding(rel, ShapeIdentityAdapter.webServiceApiRuleId, Severity.Error, 3, 30)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(lateColumn)).head.semanticIdentity, Absent)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(billing.copy(span = Absent))).head.semanticIdentity, Absent)
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()
    end try

  test(
    "057 raw View identity binds endpoint, position and type from the finding span; rename retains, ambiguity never guesses"
  ):
    val root = Files.createTempDirectory("fbrgates-shape-rawview-")
    try
      val rel = "modules/billing-interface/src/main/java/app/billing/api/OrderWebService.java"
      val body =
        "package app.alpha.api;\n\nimport core.framework.api.web.service.GET;\nimport core.framework.api.web.service.Path;\nimport core.framework.api.web.service.PathParam;\n\n@Path(\"/order/\")\npublic interface OrderWebService {\n\n    @GET\n    @Path(\"/:id\")\n    OrderView get(@PathParam(\"id\") String id);\n\n    @GET @Path(\"/update\") void update(String id, OrderView body);\n}\n"
      val lines = body.split("\n").toVector
      def spanAt(needle: String): (Int, Int) =
        val lineIndex = lines.indexWhere(_.contains(needle))
        (lineIndex + 1, lines(lineIndex).indexOf(needle) + 1)
      val path = root.resolve(rel)
      Files.createDirectories(path.getParent)
      Files.writeString(path, body)
      val (returnLine, returnColumn) = spanAt("OrderView get(")
      val returnFinding  = finding(rel, ShapeIdentityAdapter.rawViewRuleId, Severity.Error, returnLine, returnColumn)
      val stampedReturn  = ShapeIdentityAdapter.stamp(root, List(returnFinding)).head
      val returnIdentity = stampedReturn.semanticIdentity
      assert(returnIdentity.isDefined)
      assertEquals(returnIdentity.get.module, "modules/billing-interface")
      assertEquals(
        returnIdentity.get.components.map(component => (component.name, component.value)).toMap,
        Map(
          "http"      -> "GET",
          "interface" -> "app.alpha.api.OrderWebService",
          "position"  -> "return",
          "route"     -> "/order/:id",
          "type"      -> "OrderView"
        )
      )
      val (paramLine, paramColumn) = spanAt("OrderView body")
      val paramFinding  = finding(rel, ShapeIdentityAdapter.rawViewRuleId, Severity.Error, paramLine, paramColumn)
      val paramIdentity = ShapeIdentityAdapter.stamp(root, List(paramFinding)).head.semanticIdentity
      assert(paramIdentity.isDefined)
      assertEquals(paramIdentity.get.components.find(_.name == "position").map(_.value).toList, List("parameter:1"))
      assertEquals(paramIdentity.get.components.find(_.name == "route").map(_.value).toList, List("/order/update"))
      Files.writeString(path, body.replace("OrderView get(", "OrderView load("))
      assertEquals(ShapeIdentityAdapter.stamp(root, List(returnFinding)).head.semanticIdentity, returnIdentity)
      Files.writeString(path, body)
      val outside = finding(rel, ShapeIdentityAdapter.rawViewRuleId, Severity.Error, 1, 1)
      assertEquals(ShapeIdentityAdapter.stamp(root, List(outside)).head.semanticIdentity, Absent)
      assertEquals(
        ShapeIdentityAdapter.stamp(root, List(returnFinding.copy(span = Absent))).head.semanticIdentity,
        Absent
      )
      assertEquals(
        ShapeIdentityAdapter.capabilities.get((EngineId.AstGrep, ShapeIdentityAdapter.rawViewRuleId)).toList,
        List(fbrgates.rules.KeyCapability.Stable)
      )
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()
    end try

  test("056 library opt-out and -interface limiting ride the typed plan globs"):
    val clientRule = "shape-client-must-be-under-client-package"
    val libraryPlan = plan(
      Map(
        resolved(clientRule, exclude = List("library/**")) match
          case (k, v) => k -> v
      )
    )
    val clientFindings = List(
      finding("library/http/src/main/java/app/client/HttpClient.java", clientRule, Severity.Warning, 3, 1),
      finding("app/src/main/java/app/HttpClient.java", clientRule, Severity.Warning, 3, 1)
    )
    assertEquals(
      ShapePlanFilter.applyPlan(libraryPlan, Set.empty, clientFindings).map(_.file),
      List("app/src/main/java/app/HttpClient.java")
    )
    val interfacePlan = plan(
      Map(
        resolved(
          ShapeIdentityAdapter.webServiceApiRuleId,
          include = List("modules/*-interface/**")
        ) match
          case (k, v) => k -> v
      )
    )
    val serviceFindings = List(
      finding(
        "modules/billing-interface/src/main/java/app/api/BillingWebService.java",
        ShapeIdentityAdapter.webServiceApiRuleId,
        Severity.Error,
        3,
        1
      ),
      finding(
        "modules/billing/src/main/java/app/api/BillingWebService.java",
        ShapeIdentityAdapter.webServiceApiRuleId,
        Severity.Error,
        3,
        1
      )
    )
    assertEquals(
      ShapePlanFilter.applyPlan(interfacePlan, Set.empty, serviceFindings).map(_.file),
      List("modules/billing-interface/src/main/java/app/api/BillingWebService.java")
    )
  test(
    "message contract scope: kafka.external exempt, externalish and interface sibling scope decided by segments (ruling 16)"
  ):
    val ruleId = "shape-kafka-impl-forbid-message-contract-definitions"
    def withOptions(options: Map[String, TypedOptionValue]): ((EngineId, String), ResolvedRule) =
      (EngineId.AstGrep, ruleId) -> ResolvedRule(
        EngineId.AstGrep,
        ruleId,
        isEnabled = true,
        severity = Severity.Error,
        include = Nil,
        exclude = Nil,
        options = options
      )
    val impl     = "backend/order-service/src/main/java/app/order/kafka/OrderMessage.java"
    val external = "backend/order-service/src/main/java/app/order/kafka/external/CoreAIAsyncResultMessage.java"
    val externalish =
      "backend/order-service/src/main/java/app/order/kafka/externalish/FooMessage.java"
    val iface     = "backend/order-service-interface/src/main/java/app/order/kafka/OrderMessage.java"
    val findings  = List(impl, external, externalish, iface).map(file => finding(file, ruleId, Severity.Warning, 3, 1))
    val defaulted = ShapePlanFilter.applyPlan(plan(Map(withOptions(Map.empty))), Set.empty, findings)
    assertEquals(defaulted.map(_.file), List(impl, externalish))
    assert(defaulted.forall(_.severity == Severity.Error))
    val messaging = "backend/order-service/src/main/java/app/order/messaging/OrderMessage.java"
    val scoped = ShapePlanFilter.applyPlan(
      plan(Map(withOptions(Map("implscope" -> TypedOptionValue.Postfixes(Set("messaging")))))),
      Set.empty,
      List(finding(impl, ruleId, Severity.Warning, 3, 1), finding(messaging, ruleId, Severity.Warning, 3, 1))
    )
    assertEquals(scoped.map(_.file), List(messaging))

  test("misspelled segment map governs detected segment exactly (ruling 17B)"):
    val ruleId = "shape-forbid-misspelled-package-segment"
    def withMap(entries: Map[String, String]): ((EngineId, String), ResolvedRule) =
      (EngineId.AstGrep, ruleId) -> ResolvedRule(
        EngineId.AstGrep,
        ruleId,
        isEnabled = true,
        severity = Severity.Error,
        include = Nil,
        exclude = Nil,
        options = Map("forbiddensegments" -> TypedOptionValue.SegmentMap(entries))
      )
    def candidate(pkg: String): Finding =
      finding("src/main/java/app/OrderHandler.java", ruleId, Severity.Warning, 1, 1)
        .copy(message = s"forbidden-package-segment: $pkg")
    val kakfa     = candidate("app.kakfa.handler")
    val contoller = candidate("app.contoller.handler")
    val clean     = candidate("app.kafka.handler")
    val defaulted =
      ShapePlanFilter.applyPlan(
        plan(Map(withMap(Map("kakfa" -> "kafka")))),
        Set.empty,
        List(kakfa, contoller, clean)
      )
    assertEquals(defaulted.size, 1)
    assert(defaulted.head.message.contains("'kakfa'"), defaulted.head.message)
    assert(defaulted.head.message.contains("'kafka'"), defaulted.head.message)
    assertEquals(defaulted.head.severity, Severity.Error)
    val generalized = ShapePlanFilter.applyPlan(
      plan(Map(withMap(Map("contoller" -> "controller")))),
      Set.empty,
      List(kakfa, contoller)
    )
    assertEquals(generalized.size, 1)
    assert(generalized.head.message.contains("'contoller'"), generalized.head.message)
    assert(generalized.head.message.contains("'controller'"), generalized.head.message)
    val suppressed =
      ShapePlanFilter.applyPlan(plan(Map(withMap(Map.empty))), Set.empty, List(kakfa, contoller))
    assertEquals(suppressed, Nil)
    val alternate =
      ShapePlanFilter.applyPlan(plan(Map(withMap(Map("kakfa" -> "messaging")))), Set.empty, List(kakfa))
    assertEquals(alternate.size, 1)
    assert(alternate.head.message.contains("'messaging'"), alternate.head.message)

  test("unsupported predicate option rejected at plan capability (A5, surfaced not re-decoded)"):
    val root = Files.createTempDirectory("fbrgates-shape-policy-")
    try
      Files.createDirectory(root.resolve(".git"))
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"ast-grep\":{\"no-single-letter-semantic-local\":{\"bogusOption\":true}}}}"
      )
      ProjectPolicy.resolve(root) match
        case kyo.Result.Failure(error) =>
          assert(error.key.contains("bogusOption"), error.key)
        case kyo.Result.Success(_) => fail("unsupported option must be rejected at plan validation")
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()
end ShapePolicySuite
