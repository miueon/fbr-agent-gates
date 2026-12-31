package fbrgates.cli

import com.mylocal.errorprone.{ErrorProneChildPlan, ErrorProneChildPolicy, ErrorProneChildRule, ErrorProneScan}
import com.mylocal.tooling.{ClasspathAuthority, ClasspathSnapshot, GradleClasspath, RepoMetadata, SourceSet}
import fbrgates.rules.Severity
import kyo.{Maybe, Present, Result}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

class GradleClasspathSnapshotSuite extends munit.FunSuite:

  private val stagedRepos = mutable.ListBuffer.empty[Path]
  private val cacheFilesBefore: Set[String] =
    if Files.isDirectory(classpathCacheDirectory) then
      Files.list(classpathCacheDirectory).iterator.asScala.map(_.getFileName.toString).toSet
    else Set.empty

  override def afterAll(): Unit =
    stagedRepos.foreach(deleteRecursively)
    if Files.isDirectory(classpathCacheDirectory) then
      Files.list(classpathCacheDirectory).iterator.asScala.foreach { file =>
        if !cacheFilesBefore.contains(file.getFileName.toString) then Files.deleteIfExists(file)
      }

  private def classpathCacheDirectory: Path =
    Maybe(java.lang.System.getenv("FBR_GATES_HOME")) match
      case Present(value) if value.trim.nonEmpty =>
        Paths.get(value.trim).resolve("gradle-classpath")
      case _ =>
        Paths.get(java.lang.System.getProperty("user.home"), ".cache", "fbr-gates").resolve("gradle-classpath")

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try
        stream.iterator.asScala.toSeq.sortBy(_.toString.length).reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private def stageRepository(token: String, wrapperScript: String): Path =
    val root = Files.createTempDirectory("fbr-gates-classpath-").normalize
    stagedRepos += root
    Files.writeString(
      root.resolve("settings.gradle.kts"),
      s"""rootProject.name = "gates-classpath-$token"\ninclude("fixtures:demo")\n""",
      StandardCharsets.UTF_8
    )
    Files.writeString(root.resolve("build.gradle.kts"), s"// standalone fixture $token\n", StandardCharsets.UTF_8)
    Files.createDirectories(root.resolve("fixtures/demo/src/main/java"))
    Files.createDirectories(root.resolve("fixtures/demo/src/test/java"))
    val wrapper = root.resolve("gradlew")
    Files.writeString(wrapper, wrapperScript, StandardCharsets.UTF_8)
    assert(wrapper.toFile.setExecutable(true), "fixture wrapper must be executable")
    root
  end stageRepository

  private def emittedSnapshot: String =
    Seq(
      "FBRGATES_CLASSPATH\t:fixtures:demo\tmain\t/classpath/main-first.jar",
      "FBRGATES_CLASSPATH\t:fixtures:demo\tmain\t/classpath/main-second.jar",
      "FBRGATES_SOURCE\t:fixtures:demo\tmain\t/src/main/java",
      "FBRGATES_OUTPUT\t:fixtures:demo\tmain\t/build/classes/java/main",
      "FBRGATES_CLASSPATH\t:fixtures:demo\ttest\t/classpath/main-first.jar",
      "FBRGATES_CLASSPATH\t:fixtures:demo\ttest\t/classpath/test-junit.jar",
      "FBRGATES_SOURCE\t:fixtures:demo\ttest\t/src/main/java",
      "FBRGATES_SOURCE\t:fixtures:demo\ttest\t/src/test/java",
      "FBRGATES_OUTPUT\t:fixtures:demo\ttest\t/build/classes/java/test",
      "FBRGATES_PROJECTDEP\t:fixtures:demo\ttest\t:fixtures:demo-interface",
      "FBRGATES_CLASSPATH\t:fixtures:demo-interface\tmain\t/classpath/interface.jar",
      "FBRGATES_SOURCE\t:fixtures:demo-interface\tmain\t/src/interface/java",
      "FBRGATES_OUTPUT\t:fixtures:demo-interface\tmain\t/build/interface/classes/java/main",
      "FBRGATES_PROJECTARTIFACT\t:fixtures:demo\ttest\t:fixtures:demo-interface\t/build/interface/libs/interface.jar"
    ).mkString("\n")

  private def succeedingWrapper: String =
    val payload = emittedSnapshot.replace("$", "\\$")
    s"""#!/bin/sh
       |printf 'run\\n' >> "$$(dirname "$$0")/runs.log"
       |cat <<'FBRGATES_EOF'
       |$payload
       |FBRGATES_EOF
       |""".stripMargin

  private def failingWrapper: String =
    """#!/bin/sh
      |printf 'run\n' >> "$(dirname "$0")/runs.log"
      |echo 'Could not resolve dependency org.mockito:mockito-core for configuration testCompileClasspath' >&2
      |exit 1
      |""".stripMargin

  private def query(root: Path): Result[String, ClasspathSnapshot] =
    TestRuntime.runAsync(GradleClasspath.snapshot(root, RepoMetadata.load(root), Seq(":fixtures:demo")))

  private def gradleRuns(root: Path): Int =
    val log = root.resolve("runs.log")
    if Files.isRegularFile(log) then Files.readAllLines(log, StandardCharsets.UTF_8).asScala.count(_.nonEmpty)
    else 0

  test("Gradle snapshot keeps ordered production and test compile classpaths separate and reports outputs"):
    val root = stageRepository("ordering", succeedingWrapper)
    query(root) match
      case Result.Success(snapshot) =>
        assertEquals(snapshot.authority, ClasspathAuthority.Gradle)
        assertEquals(
          snapshot.classpath(":fixtures:demo", SourceSet.Main),
          Present(Seq(Paths.get("/classpath/main-first.jar"), Paths.get("/classpath/main-second.jar")))
        )
        assertEquals(
          snapshot.classpath(":fixtures:demo", SourceSet.Test),
          Present(Seq(Paths.get("/classpath/main-first.jar"), Paths.get("/classpath/test-junit.jar")))
        )
        assertNotEquals(
          snapshot.classpath(":fixtures:demo", SourceSet.Main),
          snapshot.classpath(":fixtures:demo", SourceSet.Test)
        )
        assertEquals(
          snapshot.projectDependencies.getOrElse(":fixtures:demo", Map.empty).getOrElse(SourceSet.Test, Nil),
          Seq(":fixtures:demo-interface")
        )
        assertEquals(
          snapshot.sourcePath(":fixtures:demo", SourceSet.Main),
          Seq(Paths.get("/src/main/java"))
        )
        assertEquals(
          snapshot.sourcePath(":fixtures:demo", SourceSet.Test),
          Seq(Paths.get("/src/main/java"), Paths.get("/src/test/java"))
        )
        // 063: the test compile classpath unions main and test jars (main compileOnly
        // jars must resolve for test groups that pull main sources from the sourcepath),
        // while the main compile classpath stays main-only and never sees test-only jars.
        assertEquals(
          snapshot.compilerClasspath(":fixtures:demo", SourceSet.Test).getOrElse(Nil),
          Seq(
            Paths.get("/classpath/main-first.jar"),
            Paths.get("/classpath/main-second.jar"),
            Paths.get("/classpath/test-junit.jar"),
            Paths.get("/classpath/interface.jar")
          )
        )
        assertEquals(
          snapshot.compilerClasspath(":fixtures:demo", SourceSet.Main).getOrElse(Nil),
          Seq(Paths.get("/classpath/main-first.jar"), Paths.get("/classpath/main-second.jar"))
        )
      case Result.Failure(diagnostic) => fail(s"expected a Gradle snapshot, got $diagnostic")
      case Result.Panic(t)            => throw t
    end match

  test("the Gradle snapshot cache is reused for unchanged build inputs and invalidated when one changes"):
    val root  = stageRepository("cache-invalidation", succeedingWrapper)
    val first = query(root)
    assertEquals(gradleRuns(root), 1)
    assert(first.isSuccess, s"expected the first query to resolve, got $first")
    val warm = query(root)
    assertEquals(warm, first)
    assertEquals(gradleRuns(root), 1)
    Files.writeString(
      root.resolve("build.gradle.kts"),
      "// standalone fixture cache-invalidation changed input\n",
      StandardCharsets.UTF_8
    )
    val invalidated = query(root)
    assertEquals(gradleRuns(root), 2)
    assert(invalidated.isSuccess, s"expected the changed build input to re-resolve, got $invalidated")

  test("Gradle resolution failure fails closed instead of substituting an inferred classpath"):
    val root = stageRepository("failing", failingWrapper)
    query(root) match
      case Result.Failure(diagnostic) =>
        assert(diagnostic.contains("Gradle"), s"diagnostic must name Gradle: $diagnostic")
        assert(diagnostic.contains("1"), s"diagnostic must name the exit code: $diagnostic")
        assert(
          diagnostic.contains("Could not resolve dependency"),
          s"diagnostic must carry the Gradle failure: $diagnostic"
        )
        assertEquals(gradleRuns(root), 1)
      case Result.Success(snapshot) =>
        fail(s"expected fail-closed, got a snapshot with ${snapshot.modules.size} module(s)")
      case Result.Panic(t) => throw t

  test("classpath failure maps to the incomplete protocol outcome and exit code 3"):
    val outcome = TestRuntime.runAsync(
      ErrorProneCommand.outcomeFromWorker(
        3,
        List(s"${ErrorProneCommand.protocolPrefix}incomplete pid=1", "incomplete semantic execution: Gradle failed"),
        Nil
      )
    )
    assertEquals(outcome.exitCode, ExitCodes.EngineUnavailable)
    assertEquals(outcome.stdout, Nil)
    assert(outcome.stderr.exists(_.contains("incomplete semantic execution")))

  test("the removed heuristic classpath resolver and its repositories are gone from owned sources"):
    assertEquals(absentClass("com.mylocal.tooling.ExternalClasspathResolver$"), true)
    assertEquals(absentClass("com.mylocal.tooling.ExternalClasspathResolver"), true)
    assertNotEquals(absentClass("com.mylocal.tooling.GradleClasspath$"), true)
    val engineSources = sourceRoot("modules/engine/src/main/scala")
    val forbidden     = Seq("descriptor.bin", "coursier", ".m2/repository", ".ivy2", "CachedModules")
    val offenders = engineSources
      .filter(file => Files.isRegularFile(file))
      .flatMap { file =>
        val text = Files.readString(file, StandardCharsets.UTF_8)
        forbidden.filter(text.contains).map(token => s"${file.getFileName}:$token")
      }
    assertEquals(offenders, Nil)

  private final case class WorkerRun(exitCode: Int, errors: Seq[String], stderr: String)

  private def stageCompileFixture(token: String): Path =
    val root = Files.createTempDirectory("fbr-gates-compile-").normalize
    stagedRepos += root
    Files.writeString(
      root.resolve("settings.gradle.kts"),
      s"""rootProject.name = "gates-compile-$token"\ninclude("fixtures:compile")\n""",
      StandardCharsets.UTF_8
    )
    Files.writeString(root.resolve("build.gradle.kts"), s"// standalone fixture $token\n", StandardCharsets.UTF_8)
    val mainSources = root.resolve("fixtures/compile/src/main/java/demo")
    val testSources = root.resolve("fixtures/compile/src/test/java/demo")
    Files.createDirectories(mainSources)
    Files.createDirectories(testSources)
    Files.writeString(
      mainSources.resolve("Service.java"),
      "package demo;\npublic final class Service {\n  public String name() { return \"service\"; }\n}\n",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      mainSources.resolve("TestOnlyProbe.java"),
      "package demo;\npublic final class TestOnlyProbe {\n  public String probe() { return TestHelper.helper(); }\n}\n",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      testSources.resolve("TestHelper.java"),
      "package demo;\npublic final class TestHelper {\n  public static String helper() { return \"helper\"; }\n}\n",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      testSources.resolve("ServiceTest.java"),
      "package demo;\npublic final class ServiceTest {\n  public String check() { return new Service().name() + TestHelper.helper(); }\n}\n",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      testSources.resolve("BrokenTest.java"),
      "package demo;\npublic final class BrokenTest {\n  public Object broken() { return MissingType.missing(); }\n}\n",
      StandardCharsets.UTF_8
    )
    Files.writeString(
      testSources.resolve("ToolLeakProbe.java"),
      "package demo;\nimport kyo.Maybe;\npublic final class ToolLeakProbe {\n  public Maybe<String> leaked() { return Maybe.empty(); }\n}\n",
      StandardCharsets.UTF_8
    )
    val wrapper = root.resolve("gradlew")
    Files.writeString(wrapper, emptyClasspathWrapper, StandardCharsets.UTF_8)
    assert(wrapper.toFile.setExecutable(true), "fixture wrapper must be executable")
    root
  end stageCompileFixture

  private val emptyClasspathWrapper: String =
    """#!/bin/sh
      |root="$(cd "$(dirname "$0")" && pwd)"
      |printf 'FBRGATES_SOURCE\t:fixtures:compile\tmain\t%s\n' "$root/fixtures/compile/src/main/java"
      |printf 'FBRGATES_SOURCE\t:fixtures:compile\ttest\t%s\n' "$root/fixtures/compile/src/main/java"
      |printf 'FBRGATES_SOURCE\t:fixtures:compile\ttest\t%s\n' "$root/fixtures/compile/src/test/java"
      |printf 'FBRGATES_OUTPUT\t:fixtures:compile\tmain\t%s\n' "$root/build/classes/java/main"
      |printf 'FBRGATES_OUTPUT\t:fixtures:compile\ttest\t%s\n' "$root/build/classes/java/test"
      |""".stripMargin

  private def runWorker(root: Path, relativeFiles: Seq[String]): WorkerRun =
    val javaExecutable = Paths.get(java.lang.System.getProperty("java.home"), "bin", "java").toString
    val outFile        = Files.createTempFile("worker-out", ".txt")
    val errFile        = Files.createTempFile("worker-err", ".txt")
    val plan = ErrorProneChildPlan(
      ErrorProneScan.catalogRuleIds.toList.sorted.map(rule =>
        ErrorProneChildRule(rule, isEnabled = true, Severity.Warning, Nil, Nil)
      )
    )
    val encodedPlan = java.util.Base64.getEncoder
      .encodeToString(ErrorProneChildPolicy.encode(plan).getBytes(StandardCharsets.UTF_8))
    val command = Seq(javaExecutable) ++ ErrorProneChildLauncher.requiredFlags ++ Seq(
      "-cp",
      java.lang.System.getProperty("java.class.path"),
      "fbrgates.cli.Main",
      ErrorProneChildLauncher.workerCommand
    ) ++ relativeFiles
    val builder = new ProcessBuilder(command*)
    builder.directory(root.toFile)
    builder.redirectOutput(outFile.toFile)
    builder.redirectError(errFile.toFile)
    builder
      .environment()
      .put(ErrorProneChildLauncher.markerEnvironmentVariable, ErrorProneChildLauncher.markerValue)
    builder.environment().put(ErrorProneChildPolicy.environmentVariable, encodedPlan)
    val process = builder.start()
    try
      if !process.waitFor(180, java.util.concurrent.TimeUnit.SECONDS) then
        process.destroyForcibly()
        fail("the isolated error-prone worker did not finish within 180s")
      val stdout = Files.readString(outFile, StandardCharsets.UTF_8)
      val stderr = Files.readString(errFile, StandardCharsets.UTF_8)
      val errors = stdout.linesIterator
        .filter(_.startsWith("FBRGATES_EP_ERROR "))
        .map(line => decodeProtocolText(line.stripPrefix("FBRGATES_EP_ERROR ")))
        .toSeq
      WorkerRun(process.exitValue(), errors, stderr)
    finally
      Files.deleteIfExists(outFile)
      Files.deleteIfExists(errFile)
  end runWorker

  private def decodeProtocolText(value: String): String =
    new String(java.util.Base64.getDecoder.decode(value), StandardCharsets.UTF_8)

  test("target compilation never sees the tool classpath and exposes source-set compiler failures"):
    val root = stageCompileFixture("classpath-isolation")
    val run = runWorker(
      root,
      Seq(
        "fixtures/compile/src/main/java/demo/Service.java",
        "fixtures/compile/src/main/java/demo/TestOnlyProbe.java",
        "fixtures/compile/src/test/java/demo/TestHelper.java",
        "fixtures/compile/src/test/java/demo/ServiceTest.java",
        "fixtures/compile/src/test/java/demo/BrokenTest.java",
        "fixtures/compile/src/test/java/demo/ToolLeakProbe.java"
      )
    )
    assertEquals(run.exitCode, ExitCodes.FindingsAtError, s"worker stderr: ${run.stderr}")
    val errors = run.errors.mkString("\n")
    assert(errors.contains("Failed module group :fixtures:compile:main"), s"production label missing: $errors")
    assert(errors.contains("TestOnlyProbe.java"), s"production separation error missing: $errors")
    assert(errors.contains("Failed module group :fixtures:compile:test"), s"test label missing: $errors")
    assert(errors.contains("BrokenTest.java"), s"genuine test compiler error missing: $errors")
    assert(
      errors.contains("ToolLeakProbe.java"),
      s"tool-only type must not resolve in target sources: $errors"
    )
    assert(
      errors.contains("package kyo does not exist") || errors.contains("cannot find symbol"),
      s"tool classpath leakage must surface as an unresolved symbol: $errors"
    )
    assert(!errors.contains("ServiceTest.java"), s"test sources must resolve production types: $errors")
    assert(!errors.contains("kyo.Maybe"), s"tool classes must never resolve in target sources: $errors")

  private def absentClass(name: String): Boolean =
    try
      Class.forName(name)
      false
    catch case _: ClassNotFoundException => true

  private def sourceRoot(relative: String): Seq[Path] =
    val repo = locateRepoRoot()
    val root = repo.resolve(relative)
    if !Files.isDirectory(root) then fail(s"expected owned source root at $root")
    val stream = Files.walk(root)
    try stream.iterator.asScala.toSeq
    finally stream.close()

  private def locateRepoRoot(): Path =
    val start         = Paths.get("").toAbsolutePath.normalize
    var current: Path = start
    var found         = false
    while current != null && !found do
      val candidate = current.resolve("modules/engine/src/main/scala")
      if Files.isDirectory(candidate) then found = true else current = current.getParent
    if current == null then fail(s"could not locate the repository root from $start")
    current
end GradleClasspathSnapshotSuite
