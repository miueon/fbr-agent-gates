package fbrgates.cli

import com.mylocal.errorprone.ErrorProneScan
import com.mylocal.tooling.{LintFinding, ModuleScanRequest, RepoMetadata, RepoModule, ScanReport}
import fbrgates.rules.Severity
import kyo.{Absent, Present, Result}

import java.nio.file.Paths

class ErrorProneDispatchSuite extends munit.FunSuite:

  private val root = Paths.get("/repo")
  private val serviceModule =
    RepoModule(":backend:service", root.resolve("backend/service"), Nil, Set.empty, Set.empty)
  private val interfaceModule =
    RepoModule(":backend:interface", root.resolve("backend/interface"), Nil, Set.empty, Set.empty)
  private val metadata =
    RepoMetadata(root, Map(serviceModule.path -> serviceModule, interfaceModule.path -> interfaceModule))
  private val serviceFile      = root.resolve("backend/service/src/main/java/Service.java")
  private val interfaceFile    = root.resolve("backend/interface/src/main/java/Api.java")
  private val interfaceFileTwo = root.resolve("backend/interface/src/main/java/ApiTwo.java")
  private val outsideFile      = root.resolve("scratch/Outside.java")

  test("mixed-module input partitions once by owning module in deterministic module order"):
    ErrorProneScan.partitionModules(metadata, Seq(interfaceFile, serviceFile, interfaceFileTwo), Absent) match
      case Result.Success(partition) =>
        assertEquals(partition.groups.map(_.module.path), List(":backend:interface", ":backend:service"))
        assertEquals(partition.groups.flatMap(_.files), Seq(interfaceFile, interfaceFileTwo, serviceFile))
        assertEquals(partition.unresolvedFiles, Nil)
      case other => fail(s"expected a mixed-module partition, got $other")

  test("explicit --module rejects a file owned by a different module naming expected and actual owners"):
    ErrorProneScan.partitionModules(metadata, Seq(serviceFile, interfaceFile), Present(":backend:service")) match
      case Result.Failure(errors) =>
        assertEquals(errors.size, 1)
        assert(errors.head.contains("--module :backend:service"))
        assert(errors.head.contains(":backend:interface"))
        assert(errors.head.contains("Api.java"))
      case other => fail(s"expected an ownership rejection, got $other")

  test("explicit --module still accepts files outside every known module for targeted scans"):
    ErrorProneScan.partitionModules(metadata, Seq(outsideFile), Present(":backend:service")) match
      case Result.Success(partition) =>
        assertEquals(partition.groups, Seq(ModuleScanRequest(serviceModule, Seq(outsideFile))))
        assertEquals(partition.unresolvedFiles, Nil)
      case other => fail(s"expected the explicit module group, got $other")

  test("unresolved ownership is partitioned separately and reported by name in the merged report"):
    ErrorProneScan.partitionModules(metadata, Seq(serviceFile, outsideFile), Absent) match
      case Result.Success(partition) =>
        assertEquals(partition.groups.map(_.module.path), List(":backend:service"))
        assertEquals(partition.unresolvedFiles, Seq(outsideFile))
        val cleanGroup: Result[List[String], ScanReport] = Result.succeed(ScanReport(Nil, Nil))
        ErrorProneScan.mergeGroupReports(root, partition, Seq(serviceModule -> cleanGroup)) match
          case Result.Success(report) =>
            assertEquals(report.findings, Nil)
            assertEquals(report.errors.size, 1)
            assert(report.errors.head.contains("Unresolved module ownership"))
            assert(report.errors.head.contains("scratch/Outside.java"))
            assert(report.hasFailures)
          case other => fail(s"expected a successful merged report, got $other")
      case other => fail(s"expected a partition with unresolved files, got $other")

  test("a compiler-failed group stays in the merged report while a tool-failed group dominates as Result.Failure"):
    val partition = ErrorProneScan.ModulePartition(
      Seq(
        ModuleScanRequest(serviceModule, Seq(serviceFile)),
        ModuleScanRequest(interfaceModule, Seq(interfaceFile))
      ),
      Nil
    )
    val warning = LintFinding(
      file = "backend/service/Service.java",
      line = 7,
      rule = "no-parameter-mutation",
      message = "[NO_PARAMETER_MUTATION] mutated",
      severity = Severity.Warning
    )
    val passing: Result[List[String], ScanReport] = Result.succeed(ScanReport(Seq(warning), Nil))
    val compilerFailure: Result[List[String], ScanReport] =
      Result.succeed(ScanReport(Nil, List("backend/interface/Api.java:3: cannot find symbol")))
    ErrorProneScan.mergeGroupReports(
      root,
      partition,
      Seq(serviceModule -> passing, interfaceModule -> compilerFailure)
    ) match
      case Result.Success(report) =>
        assertEquals(report.findings, Seq(warning))
        assertEquals(
          report.errors,
          List("Failed module group :backend:interface: backend/interface/Api.java:3: cannot find symbol")
        )
        assert(report.hasFailures)
      case other => fail(s"expected a successful merged report, got $other")
    val incomplete: Result[List[String], ScanReport] =
      Result.fail(List("incomplete semantic execution for module :backend:interface: offline"))
    val incompletePartition = ErrorProneScan.ModulePartition(partition.groups, Seq(outsideFile))
    ErrorProneScan.mergeGroupReports(
      root,
      incompletePartition,
      Seq(serviceModule -> passing, interfaceModule -> incomplete)
    ) match
      case Result.Failure(diagnostics) =>
        assertEquals(diagnostics.size, 2)
        assert(diagnostics.head.contains("Unresolved module ownership"))
        assert(diagnostics.head.contains("scratch/Outside.java"))
        assertEquals(diagnostics(1), "incomplete semantic execution for module :backend:interface: offline")
      case Result.Success(report) =>
        fail(s"expected a tool-failure result, got a successful report: $report")
      case Result.Panic(t) => throw t
end ErrorProneDispatchSuite
