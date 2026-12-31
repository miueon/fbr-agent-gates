package com.mylocal.tooling

import kyo.*
import kyo.Path as KyoPath

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.security.MessageDigest
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

enum SourceSet:
  case Main, Test

  def render: String = this match
    case Main => "main"
    case Test => "test"

object SourceSet:
  def parse(value: String): Maybe[SourceSet] =
    value match
      case "main" => Present(SourceSet.Main)
      case "test" => Present(SourceSet.Test)
      case _      => Absent

  val ordered: Seq[SourceSet] = Seq(SourceSet.Main, SourceSet.Test)
end SourceSet

final case class ModuleSourceRoots(main: Seq[Path], test: Seq[Path]):
  def all: Seq[Path] = main ++ test

  def of(sourceSet: SourceSet): Seq[Path] =
    sourceSet match
      case SourceSet.Main => main
      case SourceSet.Test => main ++ test

  def classify(file: Path): Maybe[SourceSet] =
    val normalized = file.normalize
    if test.exists(root => normalized.startsWith(root)) then Present(SourceSet.Test)
    else if main.exists(root => normalized.startsWith(root)) then Present(SourceSet.Main)
    else Absent
end ModuleSourceRoots

object ModuleSourceRoots:
  val empty = ModuleSourceRoots(Nil, Nil)

final case class RepoModule(
    path: String,
    directory: Path,
    sourceRoots: ModuleSourceRoots
):
  def gradleName: String = path.split(":").last
end RepoModule

final case class RepoMetadata(
    root: Path,
    modules: Map[String, RepoModule]
):
  lazy val modulesByDirectory: Seq[RepoModule] =
    modules.values.toSeq.sortBy(module => -module.directory.toString.length)

  def module(modulePath: String): Maybe[RepoModule] =
    Maybe.fromOption(modules.get(RepoMetadata.normalizeModulePath(modulePath)))

  def inferModule(filePath: Path): Maybe[RepoModule] =
    Maybe.fromOption(modulesByDirectory.find(module => filePath.normalize.startsWith(module.directory)))

  def resolveModule(filePath: Path, moduleOverride: Maybe[String]): Maybe[RepoModule] =
    moduleOverride.flatMap(module).orElse(inferModule(filePath))
end RepoMetadata

private val moduleCache = mutable.Map.empty[Path, RepoMetadata]

object RepoMetadata:
  private val settingsModulePattern = """"(:?[A-Za-z][A-Za-z0-9_.-]*:[^"]+)"""".r

  def normalizeModulePath(modulePath: String): String =
    if modulePath.startsWith(":") then modulePath else s":$modulePath"

  def load(root: Path): RepoMetadata =
    moduleCache.getOrElseUpdate(root.normalize, build(root.normalize))

  private def build(root: Path): RepoMetadata =
    val modules = parseSettings(root.resolve("settings.gradle.kts")).map { modulePath =>
      val moduleDirectory = root.resolve(modulePath.stripPrefix(":").replace(':', '/'))
      modulePath -> RepoModule(modulePath, moduleDirectory, discoverSourceRoots(moduleDirectory))
    }.toMap
    RepoMetadata(root, modules)
  end build

  private def parseSettings(settingsFile: Path): Seq[String] =
    if !Files.isRegularFile(settingsFile) then Nil
    else
      val source = Files.readString(settingsFile, StandardCharsets.UTF_8)
      settingsModulePattern
        .findAllMatchIn(source)
        .map(matched => normalizeModulePath(matched.group(1)))
        .toSeq
        .distinct

  private def discoverSourceRoots(moduleDirectory: Path): ModuleSourceRoots =
    def roots(relativeDirectories: Seq[String]): Seq[Path] =
      relativeDirectories.map(relative => moduleDirectory.resolve(relative)).filter(Files.isDirectory(_))
    // core-ng's dev source set extends main, so dev sources compile against the main classpath.
    ModuleSourceRoots(
      main = roots(Seq("src/main/java", "src/dev/java")),
      test = roots(Seq("src/test/java"))
    )
  end discoverSourceRoots
end RepoMetadata

enum ClasspathAuthority:
  case Gradle, Standalone
end ClasspathAuthority

final case class SourceSetClasspath(
    classpath: Seq[Path],
    sourceDirectories: Seq[Path],
    outputDirectories: Seq[Path]
)

object SourceSetClasspath:
  val empty = SourceSetClasspath(Nil, Nil, Nil)

final case class ModuleClasspath(main: SourceSetClasspath, test: SourceSetClasspath):
  def of(sourceSet: SourceSet): SourceSetClasspath =
    sourceSet match
      case SourceSet.Main => main
      case SourceSet.Test => test
end ModuleClasspath

final case class ClasspathSnapshot(
    authority: ClasspathAuthority,
    modules: Map[String, ModuleClasspath],
    projectDependencies: Map[String, Map[SourceSet, Seq[String]]],
    projectGraph: Map[String, Map[SourceSet, Seq[String]]],
    projectArtifacts: Map[String, Map[SourceSet, Seq[Path]]],
    moduleSourceRoots: Map[String, Seq[Path]]
):
  def classpath(modulePath: String, sourceSet: SourceSet): Maybe[Seq[Path]] =
    Maybe
      .fromOption(modules.get(RepoMetadata.normalizeModulePath(modulePath)))
      .map(moduleClasspath => moduleClasspath.of(sourceSet).classpath)

  // Project dependencies contribute their current sources rather than their last build artifact:
  // a stale jar or classes directory on the classpath would shadow the sources being analyzed.
  // The analyzed module's own build output is excluded for the same reason.
  def compilerClasspath(modulePath: String, sourceSet: SourceSet): Maybe[Seq[Path]] =
    val normalized = RepoMetadata.normalizeModulePath(modulePath)
    def jarsOf(path: String, set: SourceSet): Seq[Path] =
      val artifacts = projectArtifacts.get(path).flatMap(_.get(set)).getOrElse(Nil).map(_.normalize).toSet
      val outputs = modules
        .get(path)
        .toSeq
        .flatMap(module => module.main.outputDirectories ++ module.test.outputDirectories)
        .map(_.normalize)
        .toSet
      modules
        .get(path)
        .toSeq
        .flatMap(_.of(set).classpath)
        .filterNot(entry => artifacts.contains(entry.normalize) || outputs.contains(entry.normalize))
    // The test source set compiles against the production classpath as well, mirroring
    // sourcePath's main+test source union: a test group resolving main sources from the
    // sourcepath needs the main compile classpath (including its compileOnly jars) that
    // Gradle does not repeat on testCompileClasspath. Main groups stay main-only.
    def groupJars(path: String, set: SourceSet): Seq[Path] = set match
      case SourceSet.Main => jarsOf(path, SourceSet.Main)
      case SourceSet.Test => (jarsOf(path, SourceSet.Main) ++ jarsOf(path, SourceSet.Test)).distinct
    classpath(normalized, sourceSet).map { _ =>
      val dependencies = projectDependencies.get(normalized).flatMap(_.get(sourceSet)).getOrElse(Nil)
      (groupJars(normalized, sourceSet) ++ dependencies.flatMap(path => jarsOf(path, SourceSet.Main))).distinct
    }
  end compilerClasspath

  def sourcePath(modulePath: String, sourceSet: SourceSet): Seq[Path] =
    val normalized = RepoMetadata.normalizeModulePath(modulePath)
    // The test source set compiles against the production sources as well, because Gradle's test
    // classpath carries the main output that the scan replaces with its sources.
    val own = modules.get(normalized).toSeq.flatMap { module =>
      module.of(SourceSet.Main).sourceDirectories ++ module.of(sourceSet).sourceDirectories
    }
    val dependencies = projectDependencies.get(normalized).flatMap(_.get(sourceSet)).getOrElse(Nil)
    (own ++ dependencies.flatMap(path => moduleSourceRoots.get(path).getOrElse(Nil))).distinct

  // Modules that depend on this module directly or transitively, derived from Gradle's own
  // project dependency graph rather than from parsing build scripts.
  def dependents(modulePath: String): Seq[String] =
    val normalized   = RepoMetadata.normalizeModulePath(modulePath)
    val reverseEdges = mutable.Map.empty[String, Seq[String]]
    projectGraph.foreach { case (module, perSourceSet) =>
      val dependencies = SourceSet.ordered
        .flatMap(sourceSet => perSourceSet.get(sourceSet).getOrElse(Nil))
        .distinct
      dependencies.foreach(dependency =>
        reverseEdges.update(dependency, reverseEdges.getOrElse(dependency, Nil) :+ module)
      )
    }
    val visited = mutable.LinkedHashSet.empty[String]
    def visit(current: String): Unit =
      reverseEdges.get(current).getOrElse(Nil).foreach { dependent =>
        if !visited.contains(dependent) then
          visited += dependent
          visit(dependent)
      }
    visit(normalized)
    visited.toSeq
  end dependents
end ClasspathSnapshot

object ClasspathSnapshot:
  // A repository without a Gradle wrapper or binary is a standalone fixture: it declares no
  // external dependency, so its compile classpath is empty and only source roots are known.
  def standalone(metadata: RepoMetadata, modulePaths: Seq[String]): ClasspathSnapshot =
    val modules = modulePaths.map { rawModulePath =>
      val modulePath = RepoMetadata.normalizeModulePath(rawModulePath)
      val sourceRoots = metadata.module(modulePath) match
        case Present(module) => module.sourceRoots
        case Absent          => ModuleSourceRoots.empty
      modulePath -> ModuleClasspath(
        main = SourceSetClasspath.empty.copy(sourceDirectories = sourceRoots.main),
        test = SourceSetClasspath.empty.copy(sourceDirectories = sourceRoots.of(SourceSet.Test))
      )
    }.toMap
    val roots = metadata.modules.toSeq.map { case (path, module) => path -> module.sourceRoots.main }.toMap
    ClasspathSnapshot(ClasspathAuthority.Standalone, modules, Map.empty, Map.empty, Map.empty, roots)
  end standalone
end ClasspathSnapshot

private object Sha256:
  def hex(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString
end Sha256

private final case class GradleOutput(exitCode: Int, stdout: String, stderr: String)

object GradleClasspath:

  private val classpathTaskName     = "fbrGatesClasspathSnapshot"
  private val classpathMarker       = "FBRGATES_CLASSPATH"
  private val sourceMarker          = "FBRGATES_SOURCE"
  private val outputMarker          = "FBRGATES_OUTPUT"
  private val projectDepMarker      = "FBRGATES_PROJECTDEP"
  private val projectEdgeMarker     = "FBRGATES_PROJECTEDGE"
  private val projectArtifactMarker = "FBRGATES_PROJECTARTIFACT"
  private val snapshotExtension     = ".snapshot"
  private val queryTimeout          = Duration.fromNanos(java.util.concurrent.TimeUnit.SECONDS.toNanos(300))
  private val timeoutSeconds        = 300

  private val initScriptContent: String =
    """gradle.allprojects {
      |    val snapshotProject = this
      |    tasks.register("%TASK%") {
      |        doLast {
      |            val java = snapshotProject.extensions.findByName("java")
      |            if (java == null) return@doLast
      |            val sourceSets = (java as org.gradle.api.plugins.JavaPluginExtension).sourceSets
      |            for (name in listOf("main", "test")) {
      |                val sourceSet = sourceSets.findByName(name) ?: continue
      |                for (file in sourceSet.compileClasspath.files.toList()) {
      |                    println("%CLASSPATH%	" + snapshotProject.path + "	" + name + "	" + file.absolutePath)
      |                }
      |                for (dir in sourceSet.java.srcDirs.toList()) {
      |                    println("%SOURCE%	" + snapshotProject.path + "	" + name + "	" + dir.absolutePath)
      |                }
      |                for (dir in sourceSet.output.classesDirs.files.toList()) {
      |                    println("%OUTPUT%	" + snapshotProject.path + "	" + name + "	" + dir.absolutePath)
      |                }
      |                val resourcesDir = sourceSet.output.resourcesDir
      |                if (resourcesDir != null) {
      |                    println("%OUTPUT%	" + snapshotProject.path + "	" + name + "	" + resourcesDir.absolutePath)
      |                }
      |                val configuration = snapshotProject.configurations.getByName(sourceSet.compileClasspathConfigurationName)
      |                for (component in configuration.incoming.resolutionResult.allComponents.toList()) {
      |                    val id = component.id
      |                    if (id is org.gradle.api.artifacts.component.ProjectComponentIdentifier && id.projectPath != snapshotProject.path) {
      |                        println("%PROJECTDEP%	" + snapshotProject.path + "	" + name + "	" + id.projectPath)
      |                    }
      |                }
      |                for (artifact in configuration.incoming.artifacts.artifacts.toList()) {
      |                    val artifactComponent = artifact.id.componentIdentifier
      |                    if (artifactComponent is org.gradle.api.artifacts.component.ProjectComponentIdentifier && artifactComponent.projectPath != snapshotProject.path) {
      |                        println("%PROJECTARTIFACT%	" + snapshotProject.path + "	" + name + "	" + artifactComponent.projectPath + "	" + artifact.file.absolutePath)
      |                    }
      |                }
      |            }
      |        }
      |    }
      |}
      |gradle.rootProject {
      |    val graphRoot = this
      |    tasks.register("fbrGatesClasspathGraph") {
      |        doLast {
      |            for (project in graphRoot.allprojects) {
      |                for (name in listOf("main", "test")) {
      |                    val java = project.extensions.findByName("java") ?: continue
      |                    val sourceSets = (java as org.gradle.api.plugins.JavaPluginExtension).sourceSets
      |                    val sourceSet = sourceSets.findByName(name) ?: continue
      |                    val configuration = project.configurations.getByName(sourceSet.compileClasspathConfigurationName)
      |                    for (dependency in configuration.allDependencies.toList()) {
      |                        if (dependency is org.gradle.api.artifacts.ProjectDependency) {
      |                            println("%PROJECTEDGE%	" + project.path + "	" + name + "	" + dependency.path)
      |                        }
      |                    }
      |                }
      |            }
      |        }
      |    }
      |}
      |""".stripMargin
      .replace("%TASK%", classpathTaskName)
      .replace("%CLASSPATH%", classpathMarker)
      .replace("%SOURCE%", sourceMarker)
      .replace("%OUTPUT%", outputMarker)
      .replace("%PROJECTDEP%", projectDepMarker)
      .replace("%PROJECTEDGE%", projectEdgeMarker)
      .replace("%PROJECTARTIFACT%", projectArtifactMarker)

  def snapshot(
      root: Path,
      metadata: RepoMetadata,
      modulePaths: Seq[String]
  )(using Frame): Result[String, ClasspathSnapshot] < Async =
    val requested = modulePaths.map(RepoMetadata.normalizeModulePath).distinct.sorted
    if requested.isEmpty then
      Async.defer(
        Result.succeed(
          ClasspathSnapshot(ClasspathAuthority.Standalone, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty)
        )
      )
    else
      Async.defer(cacheHome).flatMap { cacheRoot =>
        Async.defer(resolveExecutable(root)).flatMap { executable =>
          executable match
            case Absent =>
              Async.defer(Result.succeed(ClasspathSnapshot.standalone(metadata, requested)))
            case Present(runner) =>
              Async
                .defer {
                  val fingerprint = buildInputFingerprint(root, metadata)
                  val cacheKey =
                    Sha256.hex(
                      s"$root\n${Sha256.hex(initScriptContent.getBytes(StandardCharsets.UTF_8))}\n$fingerprint\n${requested.mkString("\n")}"
                        .getBytes(StandardCharsets.UTF_8)
                    )
                  val cacheDirectory = classpathCacheDirectory(cacheRoot)
                  (cacheKey, cacheDirectory, readSnapshot(cacheDirectory, cacheKey, requested))
                }
                .flatMap { case (cacheKey, cacheDirectory, cached) =>
                  cached match
                    case Present(classpathSnapshot) =>
                      Async.defer(Result.succeed(withModuleSourceRoots(classpathSnapshot, metadata)))
                    case Absent =>
                      queryGradle(root, runner, requested, cacheRoot).flatMap { queried =>
                        queried match
                          case Result.Success(classpathSnapshot) =>
                            val needed  = requested ++ dependencyModules(classpathSnapshot)
                            val missing = needed.filterNot(classpathSnapshot.modules.keySet.contains)
                            val completed =
                              if missing.isEmpty then Async.defer(Result.succeed(classpathSnapshot))
                              else queryGradle(root, runner, needed.distinct.sorted, cacheRoot)
                            completed.flatMap { finalQueried =>
                              finalQueried match
                                case Result.Success(finalSnapshot) =>
                                  Async.defer {
                                    writeSnapshot(cacheDirectory, cacheKey, finalSnapshot)
                                    Result.succeed(withModuleSourceRoots(finalSnapshot, metadata))
                                  }
                                case Result.Failure(diagnostic) => Async.defer(Result.fail(diagnostic))
                                case Result.Panic(t)            => throw t
                            }
                          case Result.Failure(diagnostic) => Async.defer(Result.fail(diagnostic))
                          case Result.Panic(t)            => throw t
                      }
                }
        }
      }
    end if
  end snapshot

  private def dependencyModules(classpathSnapshot: ClasspathSnapshot): Seq[String] =
    classpathSnapshot.projectDependencies.toSeq.flatMap { case (_, perSourceSet) =>
      perSourceSet.toSeq.flatMap(_._2)
    }.distinct

  private def withModuleSourceRoots(classpathSnapshot: ClasspathSnapshot, metadata: RepoMetadata): ClasspathSnapshot =
    classpathSnapshot.copy(moduleSourceRoots = metadata.modules.toSeq.map { case (path, module) =>
      path -> module.sourceRoots.main
    }.toMap)

  private def resolveExecutable(root: Path)(using Frame): Maybe[Seq[String]] < Sync =
    val wrapper = root.resolve("gradlew")
    if Files.isRegularFile(wrapper) then
      Sync.defer(
        if Files.isExecutable(wrapper) then Present(Seq(wrapper.toString)) else Present(Seq("sh", wrapper.toString))
      )
    else Sync.defer(Absent)

  private def queryGradle(
      root: Path,
      executable: Seq[String],
      requested: Seq[String],
      cacheRoot: Path
  )(using Frame): Result[String, ClasspathSnapshot] < Async =
    Sync
      .defer {
        val cacheDirectory = classpathCacheDirectory(cacheRoot)
        Files.createDirectories(cacheDirectory)
        val initScript = Files.createTempFile(cacheDirectory, "init-", ".gradle.kts")
        Files.writeString(initScript, initScriptContent, StandardCharsets.UTF_8)
        initScript
      }
      .flatMap { initScript =>
        val arguments =
          Seq(":fbrGatesClasspathGraph") ++ requested.map(modulePath => s"$modulePath:$classpathTaskName") ++
            Seq(
              "-q",
              "--console=plain",
              "--init-script",
              initScript.toString,
              "--project-cache-dir",
              projectCacheDirectory(cacheRoot, root).toString
            )
        runGradle(root, executable, arguments).flatMap { queried =>
          Sync.defer(Files.deleteIfExists(initScript)).flatMap { _ =>
            queried match
              case Result.Success(output) if output.exitCode != 0 =>
                Sync.defer(
                  Result.fail(
                    s"Gradle classpath query failed with exit code ${output.exitCode}${StderrTail.render(output.stderr)}"
                  )
                )
              case Result.Success(output) =>
                Sync.defer(parseSnapshot(output.stdout, requested, ClasspathAuthority.Gradle))
              case Result.Failure(diagnostic) => Sync.defer(Result.fail(diagnostic))
              case Result.Panic(t)            => throw t
          }
        }
      }
  end queryGradle

  private def runGradle(
      root: Path,
      executable: Seq[String],
      arguments: Seq[String]
  )(using Frame): Result[String, GradleOutput] < Async =
    Abort
      .run[CommandException] {
        Scope.run {
          for
            process  <- Command((executable ++ arguments)*).cwd(KyoPath(root.toString)).spawn
            outFiber <- Fiber.init(Scope.run(process.stdout.run))
            errFiber <- Fiber.init(Scope.run(process.stderr.run))
            exitCode <- process.waitFor(queryTimeout)
            stdout   <- outFiber.get
            stderr   <- errFiber.get
          yield (exitCode, stdout, stderr)
        }
      }
      .map { outcome =>
        outcome match
          case Result.Success((Present(exitCode), stdout, stderr)) =>
            Result.succeed(
              GradleOutput(
                exitCode.toInt,
                new String(stdout.toArray, StandardCharsets.UTF_8),
                new String(stderr.toArray, StandardCharsets.UTF_8)
              )
            )
          case Result.Success((Absent, _, stderr)) =>
            Result.fail(
              s"Gradle classpath query did not finish within ${timeoutSeconds}s${StderrTail.render(new String(stderr.toArray, StandardCharsets.UTF_8))}"
            )
          case Result.Failure(error) => Result.fail(s"could not start Gradle: ${error.getMessage}")
          case Result.Panic(t)       => throw t
      }
  end runGradle

  private object StderrTail:
    def render(text: String): String =
      val lines = text.linesIterator.filter(_.trim.nonEmpty).toSeq
      if lines.isEmpty then "" else lines.takeRight(8).mkString("; stderr: ", "; ", "")
  end StderrTail

  private def parseSnapshot(
      source: String,
      requested: Seq[String],
      authority: ClasspathAuthority
  ): Result[String, ClasspathSnapshot] =
    val classpaths       = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[Path]]
    val sources          = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[Path]]
    val outputs          = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[Path]]
    val projectDeps      = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[String]]
    val projectEdges     = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[String]]
    val projectArtifacts = mutable.Map.empty[(String, SourceSet), mutable.ListBuffer[Path]]
    val problems         = mutable.ListBuffer.empty[String]

    def appendPath(
        target: mutable.Map[(String, SourceSet), mutable.ListBuffer[Path]],
        modulePath: String,
        sourceSet: SourceSet,
        value: String
    ): Unit =
      target.getOrElseUpdate((modulePath, sourceSet), mutable.ListBuffer.empty) += Paths.get(value)

    source.linesIterator.foreach { line =>
      val fields = line.split("\t", -1)
      if problems.isEmpty then
        if fields.length < 4 then problems += s"Gradle classpath snapshot line is malformed: $line"
        else
          val value = fields.drop(3).mkString("\t")
          SourceSet.parse(fields(2)) match
            case Absent => problems += s"Gradle classpath snapshot names an unknown source set: $line"
            case Present(sourceSet) =>
              fields(0) match
                case `classpathMarker` => appendPath(classpaths, fields(1), sourceSet, value)
                case `sourceMarker`    => appendPath(sources, fields(1), sourceSet, value)
                case `outputMarker`    => appendPath(outputs, fields(1), sourceSet, value)
                case `projectDepMarker` =>
                  projectDeps.getOrElseUpdate((fields(1), sourceSet), mutable.ListBuffer.empty) += value
                case `projectEdgeMarker` =>
                  projectEdges.getOrElseUpdate((fields(1), sourceSet), mutable.ListBuffer.empty) += value
                case `projectArtifactMarker` =>
                  if fields.length < 5 then problems += s"Gradle classpath snapshot line is malformed: $line"
                  else
                    projectArtifacts.getOrElseUpdate((fields(1), sourceSet), mutable.ListBuffer.empty) +=
                      Paths.get(fields.drop(4).mkString("\t"))
                case _ => ()
      end if
    }

    problems.toList match
      case diagnostic :: _ => Result.fail(diagnostic)
      case Nil =>
        val reported =
          (classpaths.keys.map(_._1).toSeq ++ sources.keys.map(_._1).toSeq ++ outputs.keys.map(_._1).toSeq ++
            projectDeps.keys.map(_._1).toSeq ++ projectArtifacts.keys.map(_._1).toSeq).distinct
        val missing = requested.filter(modulePath => !reported.contains(modulePath))
        if missing.nonEmpty then
          Result.fail(
            s"Gradle reported nothing for module(s) ${missing.mkString(", ")}; refusing to substitute an inferred classpath"
          )
        else
          val modules = reported.map { modulePath =>
            def of(sourceSet: SourceSet): SourceSetClasspath =
              SourceSetClasspath(
                classpath = classpaths.get((modulePath, sourceSet)).map(_.toList).getOrElse(Nil),
                sourceDirectories = sources.get((modulePath, sourceSet)).map(_.toList).getOrElse(Nil),
                outputDirectories = outputs.get((modulePath, sourceSet)).map(_.toList).getOrElse(Nil)
              )
            modulePath -> ModuleClasspath(main = of(SourceSet.Main), test = of(SourceSet.Test))
          }.toMap
          val dependencies = reported.map { modulePath =>
            val perSourceSet = SourceSet.ordered.map { sourceSet =>
              sourceSet -> projectDeps.get((modulePath, sourceSet)).map(_.toList.distinct).getOrElse(Nil)
            }.toMap
            modulePath -> perSourceSet
          }.toMap
          val graph = projectEdges.keys
            .map(_._1)
            .toSeq
            .distinct
            .map { modulePath =>
              val perSourceSet = SourceSet.ordered.map { sourceSet =>
                sourceSet -> projectEdges.get((modulePath, sourceSet)).map(_.toList.distinct).getOrElse(Nil)
              }.toMap
              modulePath -> perSourceSet
            }
            .toMap
          val artifacts = reported.map { modulePath =>
            val perSourceSet = SourceSet.ordered.map { sourceSet =>
              sourceSet -> projectArtifacts.get((modulePath, sourceSet)).map(_.toList.distinct).getOrElse(Nil)
            }.toMap
            modulePath -> perSourceSet
          }.toMap
          Result.succeed(ClasspathSnapshot(authority, modules, dependencies, graph, artifacts, Map.empty))
        end if
    end match
  end parseSnapshot

  private def readSnapshot(
      cacheDirectory: Path,
      cacheKey: String,
      requested: Seq[String]
  ): Maybe[ClasspathSnapshot] =
    val file = snapshotFile(cacheDirectory, cacheKey)
    if !Files.isRegularFile(file) then Absent
    else
      Result
        .catching[Throwable](Files.readString(file, StandardCharsets.UTF_8))
        .toMaybe
        .flatMap(source => parseSnapshot(source, requested, ClasspathAuthority.Gradle).toMaybe)

  private def writeSnapshot(cacheDirectory: Path, cacheKey: String, classpathSnapshot: ClasspathSnapshot): Unit =
    val _ = Result.catching[Throwable] {
      Files.createDirectories(cacheDirectory)
      val file = snapshotFile(cacheDirectory, cacheKey)
      val temp = Files.createTempFile(cacheDirectory, "snapshot-", ".tmp")
      Files.writeString(temp, renderSnapshot(classpathSnapshot), StandardCharsets.UTF_8)
      Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      ()
    }

  private def renderSnapshot(classpathSnapshot: ClasspathSnapshot): String =
    val lines = mutable.ListBuffer.empty[String]
    classpathSnapshot.modules.toSeq.sortBy(_._1).foreach { case (modulePath, moduleClasspath) =>
      SourceSet.ordered.foreach { sourceSet =>
        val sourceSetClasspath = moduleClasspath.of(sourceSet)
        val rendered           = sourceSet.render
        sourceSetClasspath.classpath.foreach(path => lines += s"$classpathMarker\t$modulePath\t$rendered\t$path")
        sourceSetClasspath.sourceDirectories.foreach(path => lines += s"$sourceMarker\t$modulePath\t$rendered\t$path")
        sourceSetClasspath.outputDirectories.foreach(path => lines += s"$outputMarker\t$modulePath\t$rendered\t$path")
        classpathSnapshot.projectDependencies
          .get(modulePath)
          .flatMap(_.get(sourceSet))
          .getOrElse(Nil)
          .foreach(dependency => lines += s"$projectDepMarker\t$modulePath\t$rendered\t$dependency")
        classpathSnapshot.projectArtifacts
          .get(modulePath)
          .flatMap(_.get(sourceSet))
          .getOrElse(Nil)
          .foreach(artifact => lines += s"$projectArtifactMarker\t$modulePath\t$rendered\t\t$artifact")
      }
    }
    classpathSnapshot.projectGraph.toSeq.sortBy(_._1).foreach { case (modulePath, perSourceSet) =>
      SourceSet.ordered.foreach { sourceSet =>
        perSourceSet
          .get(sourceSet)
          .getOrElse(Nil)
          .foreach(dependency => lines += s"$projectEdgeMarker\t$modulePath\t${sourceSet.render}\t$dependency")
      }
    }
    lines.mkString("\n")
  end renderSnapshot

  private def snapshotFile(cacheDirectory: Path, cacheKey: String): Path =
    cacheDirectory.resolve(s"$cacheKey$snapshotExtension")

  private def buildInputFingerprint(root: Path, metadata: RepoMetadata): String =
    val files = buildInputFiles(root, metadata)
    val descriptor = files.map { file =>
      val relative =
        Result.catching[Throwable](root.relativize(file).toString).toMaybe.getOrElse(file.toString)
      val content = if Files.isRegularFile(file) then Sha256.hex(Files.readAllBytes(file)) else "absent"
      s"$relative\t$content"
    }
    Sha256.hex(descriptor.mkString("\n").getBytes(StandardCharsets.UTF_8))
  end buildInputFingerprint

  private val rootBuildInputs = Seq(
    "settings.gradle.kts",
    "settings.gradle",
    "build.gradle.kts",
    "build.gradle",
    "gradle.properties",
    "gradle/libs.versions.toml",
    "gradle/wrapper/gradle-wrapper.properties"
  )

  private def buildInputFiles(root: Path, metadata: RepoMetadata): Seq[Path] =
    val moduleInputs = metadata.modules.values.toSeq.sortBy(_.path).flatMap { module =>
      Seq(module.directory.resolve("build.gradle.kts"), module.directory.resolve("build.gradle"))
    }
    (rootBuildInputs.map(root.resolve) ++ moduleInputs ++ buildSrcInputs(root)).distinct

  private def buildSrcInputs(root: Path): Seq[Path] =
    val buildSrc = root.resolve("buildSrc")
    if !Files.isDirectory(buildSrc) then Nil
    else
      val skipped = Set("build", ".gradle")
      Result
        .catching[Throwable](Files.walk(buildSrc))
        .toMaybe
        .toChunk
        .flatMap { stream =>
          try
            stream.iterator.asScala
              .filter(Files.isRegularFile(_))
              .filter(path => !path.iterator.asScala.exists(part => skipped.contains(part.toString)))
              .toSeq
              .sortBy(_.toString)
          finally stream.close()
        }

  private def cacheHome(using Frame): Path < Sync =
    System.env[String]("FBR_GATES_HOME").flatMap {
      case Present(home) if home.trim.nonEmpty => Sync.defer(Paths.get(home.trim))
      case _ =>
        System
          .property[String]("user.home")
          .map(home => Paths.get(home.getOrElse(""), ".cache", "fbr-gates"))
    }

  private def classpathCacheDirectory(cacheRoot: Path): Path =
    cacheRoot.resolve("gradle-classpath")

  private def projectCacheDirectory(cacheRoot: Path, root: Path): Path =
    val repoKey = Sha256.hex(root.toString.getBytes(StandardCharsets.UTF_8)).take(16)
    cacheRoot.resolve("gradle-project-cache").resolve(repoKey)
end GradleClasspath
