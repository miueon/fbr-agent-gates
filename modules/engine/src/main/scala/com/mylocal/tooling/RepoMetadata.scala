package com.mylocal.tooling

import coursier.Fetch
import coursier.parse.DependencyParser
import kyo.{Absent, Chunk, Maybe, Present, Result}

import java.io.File
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, Path, Paths, SimpleFileVisitor}
import java.security.MessageDigest
import scala.collection.mutable
import scala.io.Source
import scala.jdk.CollectionConverters.*

private val projectDependencyPattern = """project\("([^"]+)"\)""".r
private val dependencyPattern =
  """\b(?:implementation|api|compileOnly|annotationProcessor|runtimeOnly|testImplementation)\s*\(\s*"([^"]+)"""".r

private def mergeDependencyEntries(entries: Seq[(String, ModuleDependencies)]): Map[String, ModuleDependencies] =
  entries.foldLeft(Map.empty[String, ModuleDependencies]) { case (acc, (modulePath, dependencies)) =>
    acc.updated(modulePath, acc.getOrElse(modulePath, ModuleDependencies.empty).merge(dependencies))
  }

case class RepoModule(
    path: String,
    directory: Path,
    sourceRoots: Seq[Path],
    projectDependencies: Set[String],
    externalDependencies: Set[String]
):
  def gradleName: String = Chunk.from(path.split(":")).lastMaybe.getOrElse(path)

case class RepoMetadata(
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

  def transitiveProjectDependencies(modulePath: String): Seq[RepoModule] =
    val visited = mutable.LinkedHashSet.empty[String]

    def visit(currentModulePath: String): Unit =
      if !visited.contains(currentModulePath) then
        visited += currentModulePath
        modules.get(currentModulePath).foreach { currentModule =>
          currentModule.projectDependencies.foreach(visit)
        }

    visit(RepoMetadata.normalizeModulePath(modulePath))
    visited.remove(RepoMetadata.normalizeModulePath(modulePath))
    visited.toSeq.flatMap(modules.get)

  def transitiveSourceRoots(modulePath: String): Seq[Path] =
    (module(RepoMetadata.normalizeModulePath(modulePath)).toChunk ++ transitiveProjectDependencies(modulePath))
      .flatMap(_.sourceRoots)
      .distinct

  def transitiveExternalDependencies(modulePath: String): Seq[String] =
    (module(RepoMetadata.normalizeModulePath(modulePath)).toChunk ++ transitiveProjectDependencies(modulePath))
      .flatMap(_.externalDependencies)
      .distinct
end RepoMetadata

private val moduleCache   = mutable.Map.empty[Path, RepoMetadata]
private val coursierCache = mutable.Map.empty[Seq[String], Seq[Path]]

object RepoMetadata:
  def normalizeModulePath(modulePath: String): String =
    if modulePath.startsWith(":") then modulePath else s":$modulePath"

  def load(root: Path): RepoMetadata =
    moduleCache.getOrElseUpdate(root.normalize, build(root.normalize))

  private def build(root: Path): RepoMetadata =
    val settingsModules = parseSettings(root.resolve("settings.gradle.kts"))
    val emptyModules = settingsModules.map { modulePath =>
      val moduleDirectory = root.resolve(modulePath.stripPrefix(":").replace(':', File.separatorChar))
      modulePath -> RepoModule(
        path = modulePath,
        directory = moduleDirectory,
        sourceRoots = discoverSourceRoots(moduleDirectory),
        projectDependencies = Set.empty,
        externalDependencies = Set.empty
      )
    }.toMap

    val rootBuildDependencies = rootBuildDefaults(root, emptyModules.keySet)
    val buildFiles = Seq(
      root.resolve("backend/build.gradle.kts"),
      root.resolve("frontend/build.gradle.kts"),
      root.resolve("integration/build.gradle.kts"),
      root.resolve("library/build.gradle.kts")
    )

    val explicitDependencies = mergeDependencyEntries(buildFiles.flatMap(parseProjectBuildFile))

    val modules = emptyModules.map { case (modulePath, module) =>
      val mergedDeps = rootBuildDependencies
        .getOrElse(modulePath, ModuleDependencies.empty)
        .merge(explicitDependencies.getOrElse(modulePath, ModuleDependencies.empty))
      modulePath -> module.copy(
        projectDependencies = mergedDeps.projectDependencies,
        externalDependencies = mergedDeps.externalDependencies
      )
    }

    RepoMetadata(root, modules)
  end build

  private def parseSettings(settingsFile: Path): Seq[String] =
    val source = read(settingsFile)
    "\"([a-z]+:[^\"]+)\"".r
      .findAllMatchIn(source)
      .map(matchResult => normalizeModulePath(matchResult.group(1)))
      .toSeq
      .distinct

  private def discoverSourceRoots(moduleDirectory: Path): Seq[Path] =
    Seq(
      moduleDirectory.resolve("src/main/java"),
      moduleDirectory.resolve("src/test/java"),
      moduleDirectory.resolve("src/dev/java")
    ).filter(Files.exists(_))

  private def rootBuildDefaults(root: Path, modulePaths: Set[String]): Map[String, ModuleDependencies] =
    val rootBuild     = read(root.resolve("build.gradle.kts"))
    val coreNgVersion = extractVariables(rootBuild).getOrElse("coreNGVersion", "9.3.0")

    val genericDefaults = modulePaths.map { modulePath =>
      val name = modulePath.split(":").last
      val dependencies =
        if interfaceModule(name) then
          ModuleDependencies(
            projectDependencies = Set(":backend:common-interface"),
            externalDependencies = Set(s"core.framework:core-ng-api:$coreNgVersion")
          )
        else if mongoMigrationModule(name) then
          ModuleDependencies(
            projectDependencies = Set.empty,
            externalDependencies = Set(
              s"core.framework:core-ng:$coreNgVersion",
              s"core.framework:core-ng-mongo:$coreNgVersion"
            )
          )
        else if esMigrationModule(name) then
          ModuleDependencies(
            projectDependencies = Set.empty,
            externalDependencies = Set(
              s"core.framework:core-ng:$coreNgVersion",
              s"core.framework:core-ng-search:$coreNgVersion"
            )
          )
        else if applicationModule(name) || libraryModule(name) then
          ModuleDependencies(
            projectDependencies = Set.empty,
            externalDependencies = Set(s"core.framework:core-ng:$coreNgVersion")
          )
        else ModuleDependencies.empty
      modulePath -> dependencies
    }.toMap

    val explicitConfigureDependencies = parseConfigureListDependencies(rootBuild)
    genericDefaults ++ explicitConfigureDependencies.map { case (modulePath, dependencies) =>
      modulePath -> genericDefaults.getOrElse(modulePath, ModuleDependencies.empty).merge(dependencies)
    }
  end rootBuildDefaults

  private def parseProjectBuildFile(buildFile: Path): Seq[(String, ModuleDependencies)] =
    if !Files.exists(buildFile) then Nil
    else
      val prefix    = buildFile.getParent.getFileName.toString
      val source    = read(buildFile)
      val variables = extractVariables(source)
      splitProjectBlocks(source).flatMap { case (localModuleName, body) =>
        val modulePath = normalizeProjectPath(localModuleName, Present(prefix))
        extractDependencies(body, variables, Present(prefix)).toChunk.map(deps => modulePath -> deps)
      }

  private def parseConfigureListDependencies(source: String): Map[String, ModuleDependencies] =
    val variables = extractVariables(source)
    val regex     = """(?s)configure\(\s*listOf\((.*?)\)\s*\)\s*\{\s*dependencies\s*\{(.*?)\}\s*\}""".r
    mergeDependencyEntries(
      regex
        .findAllMatchIn(source)
        .flatMap { matchResult =>
          val modules = projectDependencyPattern
            .findAllMatchIn(matchResult.group(1))
            .map(m => normalizeProjectPath(m.group(1), Absent))
            .toSeq
          val dependencies = Seq(parseDependencyBody(matchResult.group(2), variables, Absent))
          modules.flatMap(module => dependencies.map(deps => module -> deps))
        }
        .toSeq
    )

  private def splitProjectBlocks(source: String): Seq[(String, String)] =
    val regex   = """project\("([^"]+)"\)\s*\{""".r
    val results = mutable.ListBuffer.empty[(String, String)]
    regex.findAllMatchIn(source).foreach { matchResult =>
      val blockStart = matchResult.end - 1
      findMatchingBrace(source, blockStart).foreach { blockEnd =>
        val body = source.substring(blockStart + 1, blockEnd)
        results += matchResult.group(1) -> body
      }
    }
    results.toList

  private def extractDependencies(
      blockSource: String,
      variables: Map[String, String],
      prefix: Maybe[String]
  ): Maybe[ModuleDependencies] =
    dependenciesBlock(blockSource).map(dependencyBody => parseDependencyBody(dependencyBody, variables, prefix))

  // The dependency body is the text between `dependencies {` and its matching close. Project blocks
  // locate it via dependenciesBlock; configure-list regex extraction yields the body directly.
  private def parseDependencyBody(
      dependencyBody: String,
      variables: Map[String, String],
      prefix: Maybe[String]
  ): ModuleDependencies =
    val projectDependencies = projectDependencyPattern
      .findAllMatchIn(dependencyBody)
      .map(matchResult => normalizeProjectPath(matchResult.group(1), prefix))
      .toSet

    val externalDependencies = dependencyPattern
      .findAllMatchIn(dependencyBody)
      .map(_.group(1))
      .map(resolveVariables(_, variables))
      .flatMap {
        case "com.azure:azure-storage-blob" =>
          Seq("com.azure:azure-storage-blob:12.26.1", "com.azure:azure-storage-common:12.25.1")
        case "com.azure:azure-identity" => Seq("com.azure:azure-identity:1.13.0")
        case coordinate                 => Seq(coordinate)
      }
      .filter(coordinate => coordinate.count(_ == ':') >= 2)
      .filterNot(_.startsWith("com.azure:azure-sdk-bom"))
      .toSet

    ModuleDependencies(projectDependencies, externalDependencies)
  end parseDependencyBody

  private def dependenciesBlock(blockSource: String): Maybe[String] =
    blockSource.indexOf("dependencies {") match
      case -1 => Absent
      case startIndex =>
        val braceIndex = blockSource.indexOf('{', startIndex)
        findMatchingBrace(blockSource, braceIndex).map { endIndex =>
          blockSource.substring(braceIndex + 1, endIndex)
        }

  private def extractVariables(source: String): Map[String, String] =
    """\b(?:val|var)\s+([A-Za-z0-9_]+)\s*=\s*"([^"]+)"""".r
      .findAllMatchIn(source)
      .map(matchResult => matchResult.group(1) -> matchResult.group(2))
      .toMap

  private def resolveVariables(value: String, variables: Map[String, String]): String =
    // Gradle allows both "${var}" and "$var" interpolation; the unbraced form is common in this repo
    // (e.g. "$freemarkerVersion"). Resolve both, leaving the original token in place when a variable
    // is unknown so the coordinate stays visibly malformed rather than silently dropped.
    "\\$\\{([A-Za-z0-9_]+)\\}|\\$([A-Za-z0-9_]+)".r.replaceAllIn(
      value,
      matchResult =>
        val name = matchResult.group(1) match
          case null =>
            matchResult.group(2) match
              case null   => ""
              case group2 => group2
          case group1 => group1
        variables.getOrElse(name, matchResult.group(0))
    )

  private def read(path: Path): String =
    Source.fromFile(path.toFile).mkString

  private def normalizeProjectPath(projectPath: String, prefix: Maybe[String]): String =
    val trimmed = projectPath.stripPrefix(":")
    val qualified =
      if trimmed.startsWith("backend:") || trimmed.startsWith("frontend:") || trimmed.startsWith(
          "integration:"
        ) || trimmed.startsWith("library:")
      then trimmed
      else prefix.map(group => s"$group:$trimmed").getOrElse(trimmed)
    normalizeModulePath(qualified)

  private def interfaceModule(name: String): Boolean =
    Seq("-service-interface", "-api-interface", "-site-interface", "-bo-interface").exists(name.endsWith)

  private def applicationModule(name: String): Boolean =
    Seq("-service", "-api", "-site", "-bo").exists(name.endsWith)

  private def libraryModule(name: String): Boolean =
    name.endsWith("-library")

  private def mongoMigrationModule(name: String): Boolean =
    name.endsWith("-mongo-migration")

  private def esMigrationModule(name: String): Boolean =
    name.endsWith("-es-migration")

  private def findMatchingBrace(source: String, openBraceIndex: Int): Maybe[Int] =
    var depth = 0
    var index = openBraceIndex
    while index < source.length do
      source.charAt(index) match
        case '{' => depth += 1
        case '}' =>
          depth -= 1
          if depth == 0 then return Present(index)
        case _ =>
      index += 1
    Absent
end RepoMetadata

case class ModuleDependencies(
    projectDependencies: Set[String],
    externalDependencies: Set[String]
):
  def merge(other: ModuleDependencies): ModuleDependencies =
    ModuleDependencies(
      projectDependencies ++ other.projectDependencies,
      externalDependencies ++ other.externalDependencies
    )

object ModuleDependencies:
  val empty = ModuleDependencies(Set.empty, Set.empty)

object ExternalClasspathResolver:
  def resolve(coordinates: Seq[String]): Result[String, Seq[Path]] =
    val normalized = coordinates.distinct.sorted
    if normalized.isEmpty then Result.succeed(Nil)
    else
      Maybe.fromOption(coursierCache.get(normalized)) match
        case Present(paths) => Result.succeed(paths)
        case Absent =>
          diskCachedResolve(normalized).map { paths =>
            coursierCache.update(normalized, paths)
            paths
          }

  private val classpathCacheDir: Path =
    Paths.get(System.getProperty("user.home"), ".cache", "fbr-lint-classpath")

  private val classpathCacheTtlMillis: Long = 7L * 24 * 60 * 60 * 1000

  private val buildGradleMaxMtimeCache = mutable.Map.empty[Path, Long]

  private def diskCachedResolve(normalized: Seq[String]): Result[String, Seq[Path]] =
    readClasspathCache(normalized) match
      case Present(paths) => Result.succeed(paths)
      case Absent =>
        resolveExpanded(normalized).map { paths =>
          writeClasspathCache(normalized, paths)
          paths
        }

  private def cacheFile(coordinates: Seq[String]): Path =
    val hex = sha256Hex(coordinates.mkString("\n").getBytes("UTF-8"))
    classpathCacheDir.resolve(s"$hex.cp")

  private def sha256Hex(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString

  private def readClasspathCache(coordinates: Seq[String]): Maybe[Seq[Path]] =
    val file = cacheFile(coordinates)
    if !Files.exists(file) || cacheStale(file) then Absent
    else
      Result
        .catching[Throwable](Source.fromFile(file.toFile).getLines().filter(_.nonEmpty).map(Paths.get(_)).toSeq)
        .toMaybe
        .filter { paths =>
          paths.nonEmpty && paths.forall(Files.isRegularFile(_))
        }

  private def cacheStale(file: Path): Boolean =
    val now       = System.currentTimeMillis()
    val fileMtime = Files.getLastModifiedTime(file).toMillis
    now - fileMtime > classpathCacheTtlMillis || fileMtime < buildGradleMaxMtime

  private def buildGradleMaxMtime: Long =
    repoRoot match
      case Present(root) => buildGradleMaxMtimeCache.getOrElseUpdate(root, computeBuildGradleMaxMtime(root))
      case Absent        => Long.MaxValue

  private def repoRoot: Maybe[Path] =
    var dir: Path = Paths.get(System.getProperty("user.dir"))
    while dir != null && !Files.exists(dir.resolve("settings.gradle.kts")) && !Files.exists(
        dir.resolve("settings.gradle")
      )
    do dir = dir.getParent
    Maybe(dir)

  private def computeBuildGradleMaxMtime(root: Path): Long =
    val skipDirs = Set(
      ".git",
      ".gradle",
      "build",
      "node_modules",
      ".scala-build",
      "out",
      "target",
      ".idea",
      "dist",
      "bin",
      ".bsp",
      "tmp"
    )
    val mtimes = mutable.ArrayBuffer.empty[Long]
    val visitor = new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
        val name = if dir.getFileName == null then "" else dir.getFileName.toString
        if skipDirs.contains(name) then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
      override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
        val name = if file.getFileName == null then "" else file.getFileName.toString
        if name.startsWith("build.gradle") then mtimes += attrs.lastModifiedTime().toMillis
        FileVisitResult.CONTINUE
    val _ = Result.catching[Throwable](Files.walkFileTree(root, visitor))
    if mtimes.isEmpty then Long.MaxValue else mtimes.max
  end computeBuildGradleMaxMtime

  private def writeClasspathCache(coordinates: Seq[String], paths: Seq[Path]): Unit =
    val _ = Result.catching[Throwable] {
      Files.createDirectories(classpathCacheDir)
      Files.write(cacheFile(coordinates), paths.map(_.toString).mkString("\n").getBytes("UTF-8"))
      ()
    }

  private def resolveExpanded(coordinates: Seq[String]): Result[String, Seq[Path]] =
    // The descriptor.bin heuristic expansion supplies Gradle-selected transitive artifacts
    // that already exist on disk. It also emits non-existent coordinates, so it never
    // drives the fetch itself: coursier resolves the declared coordinates transitively.
    val localJars = expandCoordinates(coordinates).flatMap(coordinate => findLocalJar(coordinate).toChunk).distinct
    val unresolvedDeclared = coordinates.distinct.filter(coordinate => findLocalJar(coordinate).isEmpty)
    if unresolvedDeclared.isEmpty then Result.succeed(localJars)
    else fetch(unresolvedDeclared).map(fetched => (localJars ++ fetched).distinct)

  private def expandCoordinates(coordinates: Seq[String]): Seq[String] =
    val visited = mutable.LinkedHashSet.empty[String]
    val queue   = mutable.Queue.from(coordinates.distinct)

    while queue.nonEmpty do
      val coordinate = queue.dequeue()
      if !visited.contains(coordinate) then
        visited += coordinate
        descriptorDependencies(coordinate)
          .filterNot(visited.contains)
          .foreach(queue.enqueue(_))

    visited.toSeq

  private def descriptorDependencies(coordinate: String): Seq[String] =
    coordinate.split(":").toList match
      case groupId :: artifactId :: version :: Nil =>
        descriptorFiles(groupId, artifactId, version)
          .flatMap(extractBinaryStrings)
          .sliding(3)
          .collect {
            case Seq(depGroupId, depArtifactId, depVersion)
                if looksLikeCoordinate(depGroupId, depArtifactId, depVersion) =>
              s"$depGroupId:$depArtifactId:$depVersion"
          }
          .filterNot(_ == coordinate)
          .toSeq
          .distinct
      case _ =>
        Nil

  private def fetch(coordinates: Seq[String]): Result[String, Seq[Path]] =
    val parsed = coordinates.map(coordinate => Result.fromEither(DependencyParser.dependency(coordinate, "")))
    var failure: Maybe[String] = Absent
    val dependencies           = Chunk.newBuilder[coursier.Dependency]
    val parsedIt               = parsed.iterator
    while parsedIt.hasNext && failure.isEmpty do
      parsedIt.next() match
        case Result.Success(dependency) => dependencies += dependency
        case Result.Failure(error)      => failure = Present(s"coursier could not parse dependency coordinates: $error")
        case Result.Panic(t)            => throw t
    failure match
      case Present(message) => Result.fail(message)
      case Absent =>
        Result.fromEither(Fetch().addDependencies(dependencies.result().toSeq*).either()) match
          case Result.Success(files) => Result.succeed(files.map(_.toPath))
          case Result.Failure(error) =>
            Result.fail(s"coursier could not resolve the external classpath: ${error.getMessage}")
          case Result.Panic(t) => throw t

  private def findLocalJar(coordinate: String): Maybe[Path] =
    coordinate.split(":").toList match
      case groupId :: artifactId :: version :: Nil =>
        Maybe.fromOption(
          localLookupRoots.iterator
            .flatMap(root =>
              localLookupDirectories(root, groupId, artifactId, version).iterator
                .filter(Files.exists(_))
                .flatMap(directory => findJarUnder(directory).toChunk)
            )
            .toSeq
            .headOption
        )
      case _ =>
        Absent

  private def localLookupDirectories(root: Path, groupId: String, artifactId: String, version: String): Seq[Path] =
    val dottedGroupPath = root.resolve(groupId).resolve(artifactId).resolve(version)
    val slashGroupPath  = root.resolve(groupId.replace('.', File.separatorChar)).resolve(artifactId).resolve(version)
    Seq(dottedGroupPath, slashGroupPath).distinct

  private def descriptorFiles(groupId: String, artifactId: String, version: String): Seq[Path] =
    descriptorRoots.flatMap { root =>
      val versionDirectory = root.resolve(groupId).resolve(artifactId).resolve(version)
      if !Files.isDirectory(versionDirectory) then Nil
      else
        Result.catching[Throwable](Files.list(versionDirectory)).toMaybe.toChunk.flatMap { stream =>
          try
            stream
              .iterator()
              .asScala
              .map(_.resolve("descriptor.bin"))
              .filter(Files.isRegularFile(_))
              .toSeq
          finally stream.close()
        }
    }

  private def extractBinaryStrings(path: Path): Seq[String] =
    val bytes   = Files.readAllBytes(path)
    val strings = mutable.ListBuffer.empty[String]
    val current = new StringBuilder

    def flush(): Unit =
      if current.length >= 3 then strings += current.toString
      current.clear()

    bytes.foreach { rawByte =>
      val value = rawByte & 0xff
      if value >= 32 && value <= 126 then current.append(value.toChar)
      else flush()
    }
    flush()
    strings.toSeq

  private def looksLikeCoordinate(groupId: String, artifactId: String, version: String): Boolean =
    groupId.contains(".") &&
      !groupId.startsWith("org.gradle") &&
      !artifactId.endsWith(".jar") &&
      !artifactId.endsWith(".pom") &&
      !artifactId.endsWith(".module") &&
      groupId.matches("[A-Za-z0-9_.-]+") &&
      artifactId.matches("[A-Za-z0-9_.-]+") &&
      version.matches("[A-Za-z0-9_.-]+") &&
      Chunk.from(version).headMaybe.exists(_.isDigit)

  private def findJarUnder(directory: Path): Maybe[Path] =
    if !Files.exists(directory) then Absent
    else
      Result.catching[Throwable](Files.walk(directory)).toMaybe.flatMap { stream =>
        try
          Maybe.fromOption(
            stream
              .iterator()
              .asScala
              .filter(path => Files.isRegularFile(path) && path.getFileName.toString.endsWith(".jar"))
              .toSeq
              .sortBy(_.toString.length)
              .headOption
          )
        finally stream.close()
      }

  private val localLookupRoots = Seq(
    Paths.get(System.getProperty("user.home"), ".gradle", "caches", "modules-2", "files-2.1"),
    Paths.get(System.getProperty("user.home"), ".m2", "repository"),
    Paths.get(System.getProperty("user.home"), ".ivy2", "local")
  )

  private val descriptorRoots =
    Present(Paths.get(System.getProperty("user.home"), ".gradle", "caches", "modules-2"))
      .filter(Files.isDirectory(_))
      .toChunk
      .flatMap { modulesDirectory =>
        Result.catching[Throwable](Files.list(modulesDirectory)).toMaybe.toChunk.flatMap { stream =>
          try
            stream
              .iterator()
              .asScala
              .filter(path => Files.isDirectory(path) && path.getFileName.toString.startsWith("metadata-"))
              .map(_.resolve("descriptors"))
              .filter(Files.isDirectory(_))
              .toSeq
          finally stream.close()
        }
      }
end ExternalClasspathResolver
