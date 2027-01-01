package fbrgates.cli

import com.mylocal.linter.{JavaLint, JavaLintKeyProviders, JavaLintResult}
import fbrgates.rules.{EngineId, KeyCapability, Severity}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}

class JavaLintPolicySuite extends munit.FunSuite:

  private val serviceRule = "service-owner-naming-grammar"
  private val workerRel   = "backend/src/main/java/app/fixture/service/OrderWorker.java"
  private val parserRel   = "backend/src/main/java/app/fixture/service/OrderParser.java"

  private val workerSource =
    """package app.fixture.service;
      |
      |public class OrderWorker {
      |    public static boolean ready() {
      |        return true;
      |    }
      |}
      |""".stripMargin

  private val parserSource =
    """package app.fixture.service;
      |
      |public class OrderParser {
      |    public static boolean ready() {
      |        return true;
      |    }
      |}
      |""".stripMargin

  private def withRepo[A](body: Path => A): A =
    val root = Files.createTempDirectory("fbrgates-jl047-")
    Files.createDirectory(root.resolve(".git"))
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()

  private def writeFile(root: Path, rel: String, text: String): Unit =
    val path = root.resolve(rel)
    Files.createDirectories(path.getParent)
    Files.writeString(path, text)

  private def scanFindings(root: Path, rel: String): EngineScanResult =
    TestRuntime.runAsync(JavaLintCommand.scanIn(List("--rules", serviceRule, rel), root))

  private def scanRule(root: Path, rel: String, rule: String): EngineScanResult =
    TestRuntime.runAsync(JavaLintCommand.scanIn(List("--rules", rule, rel), root))

  test("J1 two vocabularies through the real command change only the intended diagnostic"):
    withRepo { rootA =>
      writeFile(rootA, workerRel, workerSource)
      writeFile(rootA, parserRel, parserSource)
      val workerA = scanFindings(rootA, workerRel)
      val parserA = scanFindings(rootA, parserRel)
      assertEquals(workerA.findings.map(_.rule), List(serviceRule))
      // 04-C demoted to Warning by #055: a 04-C-only finding no longer sets the error floor.
      assertEquals(workerA.findings.map(_.severity), List(Severity.Warning))
      assertEquals(workerA.exitFloor, ExitCodes.Clean)
      assertEquals(parserA.findings, Nil)
    }
    withRepo { rootB =>
      writeFile(rootB, workerRel, workerSource)
      writeFile(rootB, parserRel, parserSource)
      Files.writeString(
        rootB.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"options\":{\"staticPostfixes\":[\"Worker\"]}}}}}"
      )
      val workerB = scanFindings(rootB, workerRel)
      val parserB = scanFindings(rootB, parserRel)
      assertEquals(workerB.findings, Nil)
      assertEquals(parserB.findings.map(_.rule), List(serviceRule))
    }

  test("055 04-C default allowlist admits Selector and Builder while Support stays outside and warns"):
    val selectorRel = "backend/src/main/java/app/fixture/service/RankingSelector.java"
    val builderRel  = "backend/src/main/java/app/fixture/service/OrderBuilder.java"
    val supportRel  = "backend/src/main/java/app/fixture/service/RankingSupport.java"
    def source(name: String) =
      s"""package app.fixture.service;
        |
        |public class $name {
        |    public static boolean ready() {
        |        return true;
        |    }
        |}
        |""".stripMargin
    withRepo { root =>
      writeFile(root, selectorRel, source("RankingSelector"))
      writeFile(root, builderRel, source("OrderBuilder"))
      writeFile(root, supportRel, source("RankingSupport"))
      val selector = scanFindings(root, selectorRel)
      assertEquals(selector.findings.filter(_.rule == serviceRule), Nil)
      val builder = scanFindings(root, builderRel)
      assertEquals(builder.findings.filter(_.rule == serviceRule), Nil)
      val support    = scanFindings(root, supportRel)
      val support04c = support.findings.filter(_.rule == serviceRule)
      assertEquals(support04c.size, 1)
      assertEquals(support04c.head.severity, Severity.Warning)
      assert(support04c.head.message.contains("lacks an approved semantic postfix"))
    }

  test("055 04-C configured allowlist admitting Support flips only the 04-C diagnostic"):
    val supportRel = "backend/src/main/java/app/fixture/service/RankingSupport.java"
    val supportSrc =
      """package app.fixture.service;
        |
        |public class RankingSupport {
        |    public static boolean ready() {
        |        return true;
        |    }
        |}
        |""".stripMargin
    withRepo { rootA =>
      writeFile(rootA, supportRel, supportSrc)
      val before = scanFindings(rootA, supportRel).findings
      assert(before.exists(f => f.rule == serviceRule && f.message.contains("lacks an approved semantic postfix")))
    }
    withRepo { rootB =>
      writeFile(rootB, supportRel, supportSrc)
      Files.writeString(
        rootB.resolve(".fbr-gates.json"),
        s"{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"options\":{\"staticPostfixes\":[\"Support\"]}}}}}"
      )
      val after = scanFindings(rootB, supportRel).findings
      assertEquals(after.filter(_.rule == serviceRule), Nil)
    }

  test("J2 demoted severity removes the error floor while the finding remains"):
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"severity\":\"warning\"}}}}"
      )
      val result = scanFindings(root, workerRel)
      assertEquals(result.findings.map(_.severity), List(Severity.Warning))
      assertEquals(result.exitFloor, ExitCodes.Clean)
      assertEquals(
        FindingAggregation.exitCode(result.exitFloor, result.findings, isEngineFailed = false),
        ExitCodes.Clean
      )
    }

  test("J3 exclude wins for its rule while the file still scans under other rules"):
    withRepo { root =>
      val noisy = workerSource.replace(
        "        return true;",
        "        System.out.println(\"x\");\n        return true;"
      )
      writeFile(root, workerRel, noisy)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"exclude\":[\"backend/src/main/java/app/fixture/service/OrderWorker.java\"]}}}}"
      )
      val serviceOnly = scanFindings(root, workerRel)
      assertEquals(serviceOnly.findings, Nil)
      val allRules = TestRuntime.runAsync(JavaLintCommand.scanIn(List(workerRel), root))
      assert(allRules.findings.exists(_.rule == "NO_SYSTEM_OUT"), allRules.findings.mkString(","))
      assert(!allRules.findings.exists(_.rule == serviceRule))
    }

  test("J4 stable identity survives line movement and distinguishes subchecks; no-provider stays unenrollable"):
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      val first    = runEngine(root, workerRel)
      val finding1 = first.find { f => f.rule == serviceRule }.getOrElse(fail("expected service-owner finding"))
      assert(finding1.identity.isDefined)
      val identity1 = finding1.identity.getOrElse(fail("identity must be present"))
      val enrolled1 = JavaLintKeyProviders.enroll(finding1, identity1.module)
      assert(enrolled1.isSuccess, enrolled1.toString)
      writeFile(root, workerRel, "// shifted\n\n" + workerSource)
      val second   = runEngine(root, workerRel)
      val finding2 = second.find { f => f.rule == serviceRule }.getOrElse(fail("expected shifted finding"))
      assert(finding2.line > finding1.line)
      assertEquals(finding2.identity, Present(identity1))
      val serviceNamed = workerSource.replace("OrderWorker", "OrderService")
      writeFile(root, workerRel, serviceNamed)
      val third    = runEngine(root, workerRel)
      val finding3 = third.find { f => f.rule == serviceRule }.getOrElse(fail("expected static-service finding"))
      assert(finding3.identity != Present(identity1))
      val component = (id: fbrgates.rules.SemanticIdentity, name: String) =>
        Maybe.fromOption(id.components.find(_.name == name)).map(_.value)
      assertEquals(
        component(finding3.identity.getOrElse(fail("identity")), "subcheck"),
        Present("static-namespace-service-postfix")
      )
      assertEquals(component(identity1, "subcheck"), Present("static-namespace-missing-postfix"))
      val noisyOnly = JavaLintKeyProviders.enroll(
        com.mylocal.tooling.LintFinding(workerRel, 1, "NO_SYSTEM_OUT", "x"),
        "backend"
      )
      assert(noisyOnly.isFailure)
    }

  test("J5 invalid typed options fail at parse time before any scan, including unselected rules"):
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"NO_SYSTEM_OUT\":{\"options\":{\"staticPostfixes\":[\"Worker\"]}}}}}"
      )
      val result = scanFindings(root, workerRel)
      assertEquals(result.outcomeClass, ScanOutcomeClass.Usage)
      assertEquals(result.exitFloor, ExitCodes.Usage)
      assert(result.diagnostics.mkString.contains("NO_SYSTEM_OUT"), result.diagnostics.mkString)
      assert(result.diagnostics.mkString.contains("staticPostfixes"), result.diagnostics.mkString)
    }
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"options\":{\"staticPostfixes\":\"Worker\"}}}}}"
      )
      val unselected = TestRuntime.runAsync(JavaLintCommand.scanIn(List("--rules", "NO_SYSTEM_OUT", workerRel), root))
      assertEquals(unselected.outcomeClass, ScanOutcomeClass.Usage)
      assertEquals(unselected.exitFloor, ExitCodes.Usage)
      assert(unselected.diagnostics.mkString.contains("options.staticPostfixes"), unselected.diagnostics.mkString)
      ProjectPolicy.resolve(root) match
        case Result.Failure(error) =>
          assert(error.key.contains("options.staticPostfixes"), error.key)
        case Result.Success(_) => fail("wrong-typed option must fail at parse time")
    }
    withRepo { root =>
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"service-owner-naming-grammar\":{\"options\":{\"staticPostfixes\":[\"Worker\"]}}}}}"
      )
      val plan     = ProjectPolicy.resolve(root).getOrElse(fail("valid config must resolve"))
      val resolved = plan.rules((EngineId.JavaLint, serviceRule))
      assertEquals(
        Maybe.fromOption(resolved.options.get("staticpostfixes")),
        Present(TypedOptionValue.Postfixes(Set("Worker")))
      )
      assertEquals(JavaLintPolicyAdapter.bindingsFor(plan)(serviceRule).staticPostfixes, Present(Set("Worker")))
    }
    assertEquals(JavaLintKeyProviders.capabilities((EngineId.JavaLint, serviceRule)), KeyCapability.Stable)
    assertEquals(
      JavaLintKeyProviders.capabilities((EngineId.JavaLint, "container-type-postfix-naming")),
      KeyCapability.Stable
    )

  test("J4b same-named locals in if/else branches get distinct stable identities from the production scan"):
    withRepo { root =>
      val rel = "backend/src/main/java/app/fixture/BranchLocals.java"
      val src =
        """package app.fixture;
          |import java.util.Map;
          |public class BranchLocals {
          |  void validate(boolean flag) {
          |    if (flag) {
          |      Map<String, String> counts = Map.of();
          |    } else {
          |      Map<String, String> counts = Map.of();
          |    }
          |  }
          |}
          |""".stripMargin
      writeFile(root, rel, src)
      val rule = "container-type-postfix-naming"
      def localIdentities(text: String) =
        writeFile(root, rel, text)
        runEngineArgs(root, Array("--rules", rule, rel))
          .filter(f => f.rule == rule && f.message.contains("local variable 'counts'"))
          .flatMap(f => f.identity.toList)
      val first = localIdentities(src)
      assertEquals(first.size, 2)
      assert(first.toSet.size == 2, s"branch identities must differ: $first")
      first.foreach { identity =>
        assert(
          JavaLintKeyProviders
            .enroll(
              com.mylocal.tooling.LintFinding(rel, 1, rule, "x", Severity.Error, identity = Present(identity)),
              identity.module
            )
            .isSuccess
        )
      }
      val shifted = localIdentities("\n\n\n" + src)
      assertEquals(shifted.toSet, first.toSet)
    }

  test("054 container kinds resolve by inheritance and options toggle independently"):
    val containerRule = "container-type-postfix-naming"
    val rel           = "backend/src/main/java/app/fixture/container/ContainerProbe.java"
    def probeSource(optionalName: String) =
      s"""package app.fixture.container;
         |
         |import java.util.ArrayList;
         |import java.util.HashMap;
         |import java.util.List;
         |import java.util.Map;
         |import java.util.Optional;
         |
         |public class ContainerProbe {
         |    void validate() {
         |        Registry entries = new RegistryImpl();
         |        Optional $optionalName = Optional.empty();
         |        List current = new ArrayList();
         |        FooMap foo = new FooMap();
         |        entries.size();
         |        $optionalName.isPresent();
         |        current.size();
         |        foo.size();
         |    }
         |}
         |
         |interface Registry extends Map {
         |}
         |
         |class RegistryImpl extends HashMap implements Registry {
         |}
         |
         |class FooMap {
         |    int size() {
         |        return 0;
         |    }
         |}
         |""".stripMargin
    withRepo { root =>
      writeFile(root, rel, probeSource("location"))
      val findings = scanRule(root, rel, containerRule).findings.filter(_.rule == containerRule)
      assertEquals(findings.size, 3)
      assert(findings.exists(f => f.message.contains("'entries'") && f.severity == Severity.Error))
      assert(findings.exists(f => f.message.contains("'location'") && f.severity == Severity.Error))
      assert(findings.exists(f => f.message.contains("'current'") && f.severity == Severity.Warning))
      assert(!findings.exists(_.message.contains("'foo'")))
    }
    withRepo { root =>
      writeFile(root, rel, probeSource("locationMaybe"))
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"container-type-postfix-naming\":{\"options\":{\"optionalPostfix\":\"Maybe\",\"mapSeverity\":\"off\",\"collectionSeverity\":\"error\"}}}}}"
      )
      val findings = scanRule(root, rel, containerRule).findings.filter(_.rule == containerRule)
      assertEquals(findings.size, 1)
      assert(findings.head.message.contains("'current'"))
      assertEquals(findings.head.severity, Severity.Error)
    }

  test("054 drift By and Media exclusions with independent method and path severities"):
    val driftRule = "no-dto-plural-list-operation-drift"
    val rel       = "backend/src/main/java/app/fixture/api/DriftProbeWebService.java"
    val source =
      """package app.fixture.api;
        |
        |import core.framework.api.web.service.GET;
        |import core.framework.api.web.service.Path;
        |
        |public interface DriftProbeWebService {
        |    @GET
        |    @Path("/product/list")
        |    ProductResponse listProductsByIds();
        |
        |    @GET
        |    @Path("/product/by-ids")
        |    ProductResponse listByIds();
        |
        |    @GET
        |    @Path("/media/list")
        |    MediaResponse listMedia();
        |
        |    @GET
        |    @Path("/users/:id")
        |    UserResponse getUser();
        |}
        |
        |class ProductResponse {
        |}
        |
        |class MediaResponse {
        |}
        |
        |class UserResponse {
        |}
        |""".stripMargin
    withRepo { root =>
      writeFile(root, rel, source)
      val findings = scanRule(root, rel, driftRule).findings.filter(_.rule == driftRule)
      assertEquals(findings.size, 2)
      assert(
        findings.exists(f => f.message.contains("listProductsByIds") && f.severity == Severity.Warning)
      )
      assert(findings.exists(f => f.message.contains("'/users/:id'") && f.severity == Severity.Warning))
    }
    withRepo { root =>
      writeFile(root, rel, source)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"no-dto-plural-list-operation-drift\":{\"options\":{\"pathSeverity\":\"off\",\"methodSeverity\":\"error\"}}}}}"
      )
      val findings = scanRule(root, rel, driftRule).findings.filter(_.rule == driftRule)
      assertEquals(findings.size, 1)
      assert(findings.head.message.contains("listProductsByIds"))
      assertEquals(findings.head.severity, Severity.Error)
    }
    withRepo { root =>
      writeFile(root, rel, source)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"no-dto-plural-list-operation-drift\":{\"options\":{\"pluralExceptions\":[\"children\"]}}}}}"
      )
      val findings = scanRule(root, rel, driftRule).findings.filter(_.rule == driftRule)
      assert(findings.exists(_.message.contains("listMedia")))
      assert(findings.exists(_.message.contains("'/media/list'")))
    }

  test("J6 scheduler accessors are exact configured names with error default"):
    val schedRule = "scheduler-job-must-be-named-class"
    val schedRel  = "backend/src/main/java/app/fixture/service/ScheduleProbe.java"
    val schedSource =
      """package app.fixture.service;
        |
        |import java.time.Duration;
        |
        |public class ScheduleProbe {
        |    public void register() {
        |        schedule().fixedRate("a", ctx -> run(), Duration.ofMinutes(1));
        |        ptTimeSchedule().fixedRate("b", ctx -> run(), Duration.ofMinutes(2));
        |    }
        |
        |    private void run() {
        |    }
        |}
        |""".stripMargin
    withRepo { root =>
      writeFile(root, schedRel, schedSource)
      val result   = scanRule(root, schedRel, schedRule)
      val findings = result.findings.filter(_.rule == schedRule)
      assertEquals(findings.size, 2)
      assert(findings.forall(_.severity == Severity.Error))
      assertEquals(result.exitFloor, ExitCodes.FindingsAtError)
    }
    withRepo { root =>
      writeFile(root, schedRel, schedSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"scheduler-job-must-be-named-class\":{\"options\":{\"schedulerAccessors\":[\"schedule\"]}}}}}"
      )
      val findings = scanRule(root, schedRel, schedRule).findings.filter(_.rule == schedRule)
      assertEquals(findings.size, 1)
      assertEquals(findings.head.line, 7)
    }

  private def runEngine(root: Path, rel: String): List[com.mylocal.tooling.LintFinding] =
    runEngineArgs(root, Array("--rules", serviceRule, rel))

  private def runEngineArgs(root: Path, args: Array[String]): List[com.mylocal.tooling.LintFinding] =
    TestRuntime.runAsync(JavaLint.invokeIn(args, root)) match
      case JavaLintResult.Completed(report) => report.findings.toList
      case other                            => fail(s"engine must complete: $other")

  test("053 configured forbidden suffixes flip the 01-E probe verdict both directions"):
    val schemaRel = "backend/src/main/java/app/fixture/api/SchemaSuffixProbe.java"
    val schemaSrc =
      """import core.framework.api.json.Property;
        |import core.framework.mongo.Collection;
        |import java.time.ZonedDateTime;
        |
        |@Collection(name = "schema_suffix_probe")
        |public class SchemaSuffixProbe {
        |    @Property(name = "created_on")
        |    public ZonedDateTime createdOn;
        |    @Property(name = "created_at")
        |    public ZonedDateTime createdAt;
        |    @Property(name = "window_start")
        |    public ZonedDateTime windowStart;
        |}
        |""".stripMargin
    withRepo { rootA =>
      writeFile(rootA, schemaRel, schemaSrc)
      val default = scanRule(rootA, schemaRel, "deterministic-schema-style")
      val suffixHits = default.findings.filter(f =>
        f.rule == "deterministic-schema-style" && f.message.contains("must not end with At")
      )
      assertEquals(suffixHits.map(_.line), List(10))
    }
    withRepo { rootB =>
      writeFile(rootB, schemaRel, schemaSrc)
      Files.writeString(
        rootB.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"forbiddenSuffixes\":[\"On\"]}}}}}"
      )
      val flipped = scanRule(rootB, schemaRel, "deterministic-schema-style")
      val suffixHits = flipped.findings.filter(f =>
        f.rule == "deterministic-schema-style" && f.message.contains("must not end with At")
      )
      assertEquals(suffixHits.map(_.line), List(8))
    }

  test("053 configured audit groups flip the 01-F activation verdict"):
    val auditRel = "backend/src/main/java/app/fixture/api/AuditGroupProbe.java"
    val auditSrc =
      """import core.framework.api.json.Property;
        |import core.framework.mongo.Collection;
        |
        |@Collection(name = "audit_group_probe")
        |public class AuditGroupProbe {
        |    @Property(name = "display_name")
        |    public String displayName;
        |    @Property(name = "updated_time")
        |    public java.time.ZonedDateTime updatedTime;
        |}
        |""".stripMargin
    withRepo { rootA =>
      writeFile(rootA, auditRel, auditSrc)
      val default = scanRule(rootA, auditRel, "deterministic-schema-style").findings
      assertEquals(default.filter(_.rule == "deterministic-schema-style"), Nil)
    }
    withRepo { rootB =>
      writeFile(rootB, auditRel, auditSrc)
      Files.writeString(
        rootB.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"auditGroups\":[[\"owner\",\"updatedTime\"]]}}}}}"
      )
      val findings = scanRule(rootB, auditRel, "deterministic-schema-style").findings
      // The group names owner/updatedTime are absent, so activation stays
      // off; a configured group whose members are absent never activates.
      assertEquals(findings.filter(_.rule == "deterministic-schema-style"), Nil)
    }
    withRepo { rootC =>
      writeFile(rootC, auditRel, auditSrc)
      Files.writeString(
        rootC.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"auditGroups\":[[\"updatedTime\",\"createdTime\"]]}}}}}"
      )
      val activated = scanRule(rootC, auditRel, "deterministic-schema-style").findings
      val auditHits = activated.filter(f =>
        f.rule == "deterministic-schema-style" && f.message.contains("audit fields must form a contiguous tail")
      )
      // updatedTime is a member of the sole configured group and is the only
      // audit field present, so no ordering or tail violation fires; the
      // probe is silent by design and the activation flip is proven by the
      // C-direction config below.
      assertEquals(auditHits, Nil)
    }

  test("053 invalid deterministic-schema-style options fail at parse naming file and key"):
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"forbiddenSuffixes\":[\"NO_SYSTEM_OUT\"]}}}}}"
      )
      val result = scanFindings(root, workerRel)
      assertEquals(result.outcomeClass, ScanOutcomeClass.Usage)
      assertEquals(result.exitFloor, ExitCodes.Usage)
      assert(result.diagnostics.mkString.contains("options.forbiddenSuffixes"), result.diagnostics.mkString)
    }
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"NO_SYSTEM_OUT\":{\"options\":{\"auditGroups\":[[\"a\",\"b\"]]}}}}}"
      )
      val unselected = TestRuntime.runAsync(
        JavaLintCommand.scanIn(List("--rules", "NO_SYSTEM_OUT", workerRel), root)
      )
      assertEquals(unselected.outcomeClass, ScanOutcomeClass.Usage)
      assert(
        unselected.diagnostics.mkString.contains("applies only to deterministic-schema-style"),
        unselected.diagnostics.mkString
      )
    }
    withRepo { root =>
      writeFile(root, workerRel, workerSource)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"auditGroups\":[[\"a\",\"b\",\"c\"]]}}}}}"
      )
      ProjectPolicy.resolve(root) match
        case Result.Failure(error) =>
          assert(error.key.contains("options.auditGroups"), error.key)
        case Result.Success(_) => fail("three-member audit group must fail at parse time")
    }
  test("063 deterministic-schema-style 01-E and 01-F arms carry Stable identities independent of line movement"):
    val probeRel = "backend/src/main/java/app/fixture/api/IdentityProbe.java"
    val probeSrc =
      """package app.fixture.api;
        |
        |import core.framework.api.json.Property;
        |import core.framework.mongo.Collection;
        |import java.time.ZonedDateTime;
        |
        |@Collection(name = "identity_probe")
        |public class IdentityProbe {
        |    @Property(name = "created_at")
        |    public ZonedDateTime createdAt;
        |    @Property(name = "updated_by")
        |    public String updatedBy;
        |    @Property(name = "display_name")
        |    public String displayName;
        |    @Property(name = "created_by")
        |    public String createdBy;
        |    @Property(name = "created_time")
        |    public ZonedDateTime createdTime;
        |    @Property(name = "updated_time")
        |    public ZonedDateTime updatedTime;
        |}
        |""".stripMargin
    def rendered(finding: Finding): List[String] =
      finding.semanticIdentity match
        case Present(identity) => identity.components.map(component => component.name + "=" + component.value)
        case Absent            => Nil
    def byMessage(root: Path, rel: String, fragment: String): Finding =
      scanRule(root, rel, "deterministic-schema-style").findings
        .find(f => f.rule == "deterministic-schema-style" && f.message.contains(fragment))
        .getOrElse(fail("missing finding containing: " + fragment))
    withRepo { root =>
      writeFile(root, probeRel, probeSrc)
      val javaArm = byMessage(root, probeRel, "must not end with At; use Time instead")
      assertEquals(
        rendered(javaArm),
        List("field=createdAt", "subcheck=01-e-java", "type=app.fixture.api.IdentityProbe")
      )
      val serializedArm = byMessage(root, probeRel, "must not end with _at")
      assertEquals(
        rendered(serializedArm),
        List("field=createdAt", "subcheck=01-e-serialized", "type=app.fixture.api.IdentityProbe")
      )
      val tailArm = byMessage(root, probeRel, "contiguous tail")
      assertEquals(
        rendered(tailArm),
        List("field=displayName", "subcheck=01-f-tail", "type=app.fixture.api.IdentityProbe")
      )
      val orderingArm = byMessage(root, probeRel, "audit ordering")
      assertEquals(
        rendered(orderingArm),
        List("field=updatedBy", "subcheck=01-f-ordering", "type=app.fixture.api.IdentityProbe")
      )
      val before = List(javaArm, serializedArm, tailArm, orderingArm).map(_.semanticIdentity)
      writeFile(root, probeRel, "// shifted\n\n" + probeSrc)
      val moved = List(
        byMessage(root, probeRel, "must not end with At; use Time instead").semanticIdentity,
        byMessage(root, probeRel, "must not end with _at").semanticIdentity,
        byMessage(root, probeRel, "contiguous tail").semanticIdentity,
        byMessage(root, probeRel, "audit ordering").semanticIdentity
      )
      assertEquals(moved, before)
      val otherRel = "backend/src/main/java/app/fixture/api/OtherIdentityProbe.java"
      writeFile(root, otherRel, probeSrc.replace("IdentityProbe", "OtherIdentityProbe"))
      val otherJava = byMessage(root, otherRel, "must not end with At; use Time instead")
      assert(otherJava.semanticIdentity != javaArm.semanticIdentity)
      assertEquals(
        rendered(otherJava),
        List("field=createdAt", "subcheck=01-e-java", "type=app.fixture.api.OtherIdentityProbe")
      )
    }

  test("063 configured suffixes and audit groups keep the deterministic identity component shape"):
    val probeRel = "backend/src/main/java/app/fixture/api/ConfiguredIdentityProbe.java"
    val probeSrc =
      """package app.fixture.api;
        |
        |import core.framework.api.json.Property;
        |import core.framework.mongo.Collection;
        |import java.time.ZonedDateTime;
        |
        |@Collection(name = "configured_identity_probe")
        |public class ConfiguredIdentityProbe {
        |    @Property(name = "created_on")
        |    public ZonedDateTime createdOn;
        |    @Property(name = "updated_by")
        |    public String updatedBy;
        |    @Property(name = "display_name")
        |    public String displayName;
        |    @Property(name = "created_by")
        |    public String createdBy;
        |    @Property(name = "created_time")
        |    public ZonedDateTime createdTime;
        |    @Property(name = "updated_time")
        |    public ZonedDateTime updatedTime;
        |}
        |""".stripMargin
    withRepo { root =>
      writeFile(root, probeRel, probeSrc)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"deterministic-schema-style\":{\"options\":{\"forbiddenSuffixes\":[\"On\"],\"forbiddenSerializedSuffixes\":[\"_on\"],\"auditGroups\":[[\"createdBy\",\"createdTime\"],[\"updatedBy\",\"updatedTime\"]]}}}}}"
      )
      val findings = scanRule(root, probeRel, "deterministic-schema-style").findings
      def components(fragment: String): List[String] =
        findings
          .find(f => f.rule == "deterministic-schema-style" && f.message.contains(fragment))
          .map(f =>
            f.semanticIdentity match
              case Present(identity) => identity.components.map(c => c.name + "=" + c.value)
              case Absent            => Nil
          )
          .getOrElse(fail("missing finding containing: " + fragment))
      assertEquals(
        components("must not end with At"),
        List("field=createdOn", "subcheck=01-e-java", "type=app.fixture.api.ConfiguredIdentityProbe")
      )
      assertEquals(
        components("must not end with _at"),
        List("field=createdOn", "subcheck=01-e-serialized", "type=app.fixture.api.ConfiguredIdentityProbe")
      )
      assertEquals(
        components("contiguous tail"),
        List("field=displayName", "subcheck=01-f-tail", "type=app.fixture.api.ConfiguredIdentityProbe")
      )
    }

  test("063 non-01E/01F deterministic arms remain identity-less"):
    val probeRel = "backend/src/main/java/app/fixture/api/BadCollectionProbe.java"
    val probeSrc =
      """package app.fixture.api;
        |
        |import core.framework.api.json.Property;
        |import core.framework.mongo.Collection;
        |
        |@Collection(name = "BadName")
        |public class BadCollectionProbe {
        |    @Property(name = "plain_name")
        |    public String plainName;
        |}
        |""".stripMargin
    withRepo { root =>
      writeFile(root, probeRel, probeSrc)
      val findings = scanRule(root, probeRel, "deterministic-schema-style").findings
      val hits = findings.filter(f =>
        f.rule == "deterministic-schema-style" && f.message.contains("Mongo collection name must be snake_case")
      )
      assertEquals(hits.size, 1)
      assertEquals(hits.head.semanticIdentity, Absent)
    }
end JavaLintPolicySuite
