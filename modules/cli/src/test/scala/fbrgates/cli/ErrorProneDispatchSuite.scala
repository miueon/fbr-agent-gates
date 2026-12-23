package fbrgates.cli

import com.mylocal.errorprone.ErrorProneScan
import com.mylocal.tooling.{
  LintFinding,
  ModuleScanRequest,
  ModuleSourceRoots,
  RepoMetadata,
  RepoModule,
  ScanReport,
  SourceSet
}
import fbrgates.rules.Severity
import kyo.{Absent, Present, Result}

import java.nio.file.{Path, Paths}

class ErrorProneDispatchSuite extends munit.FunSuite:

  private val root              = Paths.get("/repo")
  private val serviceMainRoot   = root.resolve("backend/service/src/main/java")
  private val serviceTestRoot   = root.resolve("backend/service/src/test/java")
  private val interfaceMainRoot = root.resolve("backend/interface/src/main/java")

  private def module(modulePath: String, mainRoots: Seq[Path], testRoots: Seq[Path]): RepoModule =
    RepoModule(
      modulePath,
      root.resolve(modulePath.stripPrefix(":").replace(':', '/')),
      ModuleSourceRoots(mainRoots, testRoots)
    )

  private val serviceModule   = module(":backend:service", Seq(serviceMainRoot), Seq(serviceTestRoot))
  private val interfaceModule = module(":backend:interface", Seq(interfaceMainRoot), Nil)
  private val metadata =
    RepoMetadata(root, Map(serviceModule.path -> serviceModule, interfaceModule.path -> interfaceModule))

  private val serviceFile      = serviceMainRoot.resolve("Service.java")
  private val serviceTestFile  = serviceTestRoot.resolve("ServiceTest.java")
  private val interfaceFile    = interfaceMainRoot.resolve("Api.java")
  private val interfaceFileTwo = interfaceMainRoot.resolve("ApiTwo.java")
  private val outsideFile      = root.resolve("scratch/Outside.java")

  private def mainGroup(module: RepoModule, files: Seq[Path]): ErrorProneScan.ModuleScanGroup =
    ErrorProneScan.ModuleScanGroup(SourceSet.Main, ModuleScanRequest(module, files))

  test("mixed-module input partitions once by owning module and source set in deterministic order"):
    ErrorProneScan.partitionModules(metadata, Seq(interfaceFile, serviceFile, interfaceFileTwo), Absent) match
      case Result.Success(partition) =>
        assertEquals(
          partition.groups,
          Seq(
            mainGroup(interfaceModule, Seq(interfaceFile, interfaceFileTwo)),
            mainGroup(serviceModule, Seq(serviceFile))
          )
        )
        assertEquals(partition.unresolvedFiles, Nil)
      case other => fail(s"expected a mixed-module partition, got $other")

  test("production and test sources split into separate source-set groups with production first"):
    ErrorProneScan.partitionModules(metadata, Seq(serviceTestFile, serviceFile), Absent) match
      case Result.Success(partition) =>
        assertEquals(
          partition.groups,
          Seq(
            mainGroup(serviceModule, Seq(serviceFile)),
            ErrorProneScan.ModuleScanGroup(SourceSet.Test, ModuleScanRequest(serviceModule, Seq(serviceTestFile)))
          )
        )
      case other => fail(s"expected a source-set partition, got $other")

  test("explicit --module rejects a file owned by a different module naming expected and actual owners"):
    ErrorProneScan.partitionModules(metadata, Seq(serviceFile, interfaceFile), Present(":backend:service")) match
      case Result.Failure(errors) =>
        assertEquals(errors.size, 1)
        assert(errors.head.contains("--module :backend:service"))
        assert(errors.head.contains(":backend:interface"))
        assert(errors.head.contains("Api.java"))
      case other => fail(s"expected an ownership rejection, got $other")

  test("explicit --module still accepts files outside every known module as production sources"):
    ErrorProneScan.partitionModules(metadata, Seq(outsideFile), Present(":backend:service")) match
      case Result.Success(partition) =>
        assertEquals(partition.groups, Seq(mainGroup(serviceModule, Seq(outsideFile))))
        assertEquals(partition.unresolvedFiles, Nil)
      case other => fail(s"expected the explicit module group, got $other")

  test("unresolved ownership is partitioned separately and reported by name in the merged report"):
    ErrorProneScan.partitionModules(metadata, Seq(serviceFile, outsideFile), Absent) match
      case Result.Success(partition) =>
        assertEquals(partition.groups.map(_.request.module.path), List(":backend:service"))
        assertEquals(partition.unresolvedFiles, Seq(outsideFile))
        val cleanGroup: Result[List[String], ScanReport] = Result.succeed(ScanReport(Nil, Nil))
        ErrorProneScan.mergeGroupReports(
          root,
          partition,
          Seq(mainGroup(serviceModule, Seq(serviceFile)) -> cleanGroup)
        ) match
          case Result.Success(report) =>
            assertEquals(report.findings, Nil)
            assertEquals(report.errors.size, 1)
            assert(report.errors.head.contains("Unresolved module ownership"))
            assert(report.errors.head.contains("scratch/Outside.java"))
            assert(report.hasFailures)
          case other => fail(s"expected a successful merged report, got $other")
      case other => fail(s"expected a partition with unresolved files, got $other")

  test("a compiler-failed group stays in the merged report while a tool-failed group dominates as Result.Failure"):
    val serviceGroup   = mainGroup(serviceModule, Seq(serviceFile))
    val interfaceGroup = mainGroup(interfaceModule, Seq(interfaceFile))
    val partition      = ErrorProneScan.ModulePartition(Seq(serviceGroup, interfaceGroup), Nil)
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
      Seq(serviceGroup -> passing, interfaceGroup -> compilerFailure)
    ) match
      case Result.Success(report) =>
        assertEquals(report.findings, Seq(warning))
        assertEquals(
          report.errors,
          List("Failed module group :backend:interface:main: backend/interface/Api.java:3: cannot find symbol")
        )
        assert(report.hasFailures)
      case other => fail(s"expected a successful merged report, got $other")
    val incomplete: Result[List[String], ScanReport] =
      Result.fail(List("incomplete semantic execution for module :backend:interface: offline"))
    val incompletePartition = ErrorProneScan.ModulePartition(partition.groups, Seq(outsideFile))
    ErrorProneScan.mergeGroupReports(
      root,
      incompletePartition,
      Seq(serviceGroup -> passing, interfaceGroup -> incomplete)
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
