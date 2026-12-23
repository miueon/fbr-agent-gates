package com.mylocal.linter
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import scala.collection.mutable

final case class NestedTypeDeclarationSite(
    absolutePath: Path,
    layer: String,
    line: Int,
    simpleName: String,
    normalizedDeclaration: String,
    nestedDepth: Int,
    meetsNoiseFloor: Boolean
)

final class PlacementRepoIndex(
    identifierFiles: Vector[(Path, Set[String])],
    nestedSites: Map[String, Vector[NestedTypeDeclarationSite]],
    bindTargetSites: Vector[(Path, Set[String])]
):
  def isBindTarget(simpleName: String, declaringPath: Path): Boolean =
    PlacementRepoIndex.bindScopeKey(declaringPath).exists { declaringScope =>
      bindTargetSites.exists { (path, boundNames) =>
        boundNames.contains(simpleName) && PlacementRepoIndex.bindScopeKey(path).contains(declaringScope)
      }
    }
  def consumerFileCount(simpleName: String, declaringPath: Path): Int =
    val declaringPathStr = declaringPath.toString.replace('\\', '/')
    if PlacementRepoIndex.isApiContractPath(declaringPathStr) then
      val declaringPrefix = PlacementRepoIndex.moduleFamilyPrefix(declaringPathStr)
      val matches =
        identifierFiles.filter((path, identifiers) => path != declaringPath && identifiers.contains(simpleName))
      val contractConsumers =
        matches.count((path, _) => PlacementRepoIndex.isApiContractPath(path.toString.replace('\\', '/')))
      val externalConsumers = matches.count((path, _) =>
        val p = path.toString.replace('\\', '/')
        !PlacementRepoIndex.isApiContractPath(p) && (declaringPrefix.isEmpty || !p.startsWith(declaringPrefix))
      )
      contractConsumers + externalConsumers
    else identifierFiles.count((path, identifiers) => path != declaringPath && identifiers.contains(simpleName))

  def moduleScopedConsumerFileCount(simpleName: String, declaringPath: Path): Int =
    PlacementRepoIndex.bindScopeKey(declaringPath) match
      case Absent => 0
      case Present(declaringScope) =>
        identifierFiles.count { (path, identifiers) =>
          path != declaringPath &&
          identifiers.contains(simpleName) &&
          PlacementRepoIndex.bindScopeKey(path).contains(declaringScope) &&
          PlacementRepoIndex.isCapabilityCollaboratorSource(path.toString)
        }

  def sameShapeNestedSites(
      nestedTypeName: String,
      normalizedDeclaration: String,
      layer: String,
      excludingPath: Path
  ): Seq[NestedTypeDeclarationSite] =
    nestedSites
      .getOrElse(nestedTypeName, Vector.empty)
      .filter(site =>
        site.nestedDepth >= 1 && site.layer == layer && site.normalizedDeclaration == normalizedDeclaration && site.absolutePath != excludingPath
      )

  def nestedDeclarationsIn(path: Path): Seq[NestedTypeDeclarationSite] =
    nestedSites.valuesIterator.flatMap(_.filter(site => site.absolutePath == path && site.nestedDepth >= 1)).toSeq
end PlacementRepoIndex

object PlacementRepoIndex:
  private val identifierPattern       = "[A-Za-z_$][A-Za-z0-9_$]*".r
  private val declarationHeadPattern  = """\b(enum|class|record|interface)\s+([A-Za-z_$][A-Za-z0-9_$]*)""".r
  private val bindClassLiteralPattern = """(?<![.\w])bind\s*\(\s*([A-Za-z_$][A-Za-z0-9_$]*)\s*\.\s*class""".r
  private val bindConstructorPattern  = """(?<![.\w])bind\s*\(\s*new\s+([A-Za-z_$][A-Za-z0-9_$]*)""".r
  private val moduleScopePattern      = """(?:^|/)(backend|frontend|integration|library)/([^/]+)""".r
  private val skippedDirectoryNames   = Set("build", "bin", "out", "dist", "tmp", "docs", "node_modules", "gradle")
  private val cache                   = mutable.Map.empty[Path, PlacementRepoIndex]

  def isApiContractPath(displayPath: String): Boolean =
    val normalizedDisplayPath = displayPath.replace('\\', '/')
    normalizedDisplayPath.matches(
      """.*(?:^|/)(?:backend|frontend|integration|library)/[^/]*(?:-interface|-api)/src/main/java/.*"""
    ) ||
    normalizedDisplayPath.contains("tools/fixtures/java-lint/")

  def moduleFamilyPrefix(displayPath: String): String =
    val normalized = displayPath.replace('\\', '/')
    val pattern    = """(.*?/(?:backend|frontend|integration|library)/[^/]+?)(?:-interface|-api)?/""".r
    Maybe.fromOption(pattern.findFirstMatchIn(normalized)).map(_.group(1)).getOrElse("")

  // fixture files count as one module so consumer-evidence rules stay testable without production sources
  def isCapabilityCollaboratorSource(path: String): Boolean =
    val normalized = path.replace('\\', '/')
    normalized.contains("/src/main/java/") || normalized.contains("/tools/fixtures/java-lint")

  def load(root: Path): PlacementRepoIndex =
    cache.synchronized(cache.getOrElseUpdate(root, build(root)))

  // unqualified core-ng Module.bind(...) calls are the only reliable bind evidence; qualified x.bind(...) belongs to foreign APIs
  def bindScopeKey(path: Path): Maybe[String] =
    val normalized = path.toString.replace('\\', '/')
    if normalized.contains("/tools/fixtures/java-lint") then Present("tools/fixtures/java-lint")
    else
      Maybe
        .fromOption(moduleScopePattern.findFirstMatchIn(normalized))
        .map(matchResult => s"${matchResult.group(1)}/${matchResult.group(2)}")

  def extractBindTargetNames(stripped: String): Set[String] =
    (bindClassLiteralPattern.findAllMatchIn(stripped).map(_.group(1)) ++
      bindConstructorPattern.findAllMatchIn(stripped).map(_.group(1))).toSet

  private def build(root: Path): PlacementRepoIndex =
    val identifierFiles = Vector.newBuilder[(Path, Set[String])]
    val bindTargetSites = Vector.newBuilder[(Path, Set[String])]
    val nestedSites     = mutable.Map.empty[String, Vector[NestedTypeDeclarationSite]]
    walkJavaFiles(root).foreach { file =>
      Result.catching[Throwable](Files.readString(file)).toMaybe.foreach { text =>
        val stripped = stripCommentsAndLiterals(text)
        identifierFiles += ((file, identifierPattern.findAllIn(stripped).toSet))
        val boundNames = extractBindTargetNames(stripped)
        if boundNames.nonEmpty then bindTargetSites += ((file, boundNames))
        extractNestedDeclarations(stripped).foreach { declaration =>
          val site = NestedTypeDeclarationSite(
            absolutePath = file,
            layer = comparisonScopeKey(root.relativize(file).toString),
            line = declaration.line,
            simpleName = declaration.simpleName,
            normalizedDeclaration = declaration.normalizedDeclaration,
            nestedDepth = declaration.nestedDepth,
            meetsNoiseFloor = declaration.meetsNoiseFloor
          )
          nestedSites.update(site.simpleName, nestedSites.getOrElse(site.simpleName, Vector.empty) :+ site)
        }
      }
    }
    PlacementRepoIndex(identifierFiles.result(), nestedSites.toMap, bindTargetSites.result())
  end build

  def walkJavaFiles(root: Path): Seq[Path] =
    val javaFiles = mutable.ArrayBuffer.empty[Path]
    val visitor = new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
        val name = Maybe(dir.getFileName).map(_.toString).getOrElse("")
        if name.startsWith(".") || skippedDirectoryNames.contains(name) then FileVisitResult.SKIP_SUBTREE
        else FileVisitResult.CONTINUE
      override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
        if file.getFileName.toString.endsWith(".java") then javaFiles += file
        FileVisitResult.CONTINUE
    val _ = Result.catching[Throwable](Files.walkFileTree(root, visitor))
    javaFiles.toSeq.sortBy(_.toString)

  // masks comment and literal contents with spaces (length- and newline-preserving) so brace counting is safe
  def stripCommentsAndLiterals(text: String): String =
    val masked         = new Array[Char](text.length)
    var index          = 0
    var inLineComment  = false
    var inBlockComment = false
    var inString       = false
    var inChar         = false
    while index < text.length do
      val current = text.charAt(index)
      val next    = if index + 1 < text.length then Present(text.charAt(index + 1)) else Absent
      if inLineComment then
        if current == '\n' then inLineComment = false
        masked(index) = current
      else if inBlockComment then
        if current == '*' && next.contains('/') then
          masked(index) = ' '
          masked(index + 1) = ' '
          index += 1
          inBlockComment = false
        else masked(index) = if current == '\n' then '\n' else ' '
      else if inString then
        if current == '\\' then
          masked(index) = ' '
          if index + 1 < text.length then masked(index + 1) = ' '
          index += 1
        else if current == '"' then
          inString = false
          masked(index) = '"'
        else masked(index) = ' '
      else if inChar then
        if current == '\\' then
          masked(index) = ' '
          if index + 1 < text.length then masked(index + 1) = ' '
          index += 1
        else if current == '\'' then
          inChar = false
          masked(index) = '\''
        else masked(index) = ' '
      else
        (current, next) match
          case ('/', Present('/')) =>
            inLineComment = true
            masked(index) = ' '
            masked(index + 1) = ' '
            index += 1
          case ('/', Present('*')) =>
            inBlockComment = true
            masked(index) = ' '
            masked(index + 1) = ' '
            index += 1
          case ('"', _) =>
            inString = true
            masked(index) = '"'
          case ('\'', _) =>
            inChar = true
            masked(index) = '\''
          case _ => masked(index) = current
      end if
      index += 1
    end while
    new String(masked)
  end stripCommentsAndLiterals

  private final case class ExtractedDeclaration(
      simpleName: String,
      normalizedDeclaration: String,
      nestedDepth: Int,
      line: Int,
      meetsNoiseFloor: Boolean
  )

  private def extractNestedDeclarations(stripped: String): Seq[ExtractedDeclaration] =
    declarationHeadPattern.findAllMatchIn(stripped).toSeq.flatMap { headMatch =>
      val keyword          = headMatch.group(1)
      val simpleName       = headMatch.group(2)
      val headerStart      = headMatch.start
      val braceStartOption = Maybe.fromOption((headMatch.end until stripped.length).find(stripped.charAt(_) == '{'))
      // a declaration header must reach its '{' without a statement separator in between
      braceStartOption
        .filter(braceStart => !stripped.substring(headMatch.end, braceStart).contains(';'))
        .flatMap { braceStart =>
          matchingBraceEnd(stripped, braceStart).map { bodyEnd =>
            val body = stripped.substring(braceStart + 1, bodyEnd)
            val depth =
              stripped.substring(0, headerStart).count(_ == '{') - stripped.substring(0, headerStart).count(_ == '}')
            val normalizedBody = body.replaceAll("\\s+", " ").trim
            ExtractedDeclaration(
              simpleName = simpleName,
              normalizedDeclaration = s"$keyword $simpleName { $normalizedBody }",
              nestedDepth = depth,
              line = stripped.substring(0, headerStart).count(_ == '\n') + 1,
              meetsNoiseFloor = meetsNoiseFloor(keyword, body)
            )
          }
        }
    }

  private def matchingBraceEnd(stripped: String, braceStart: Int): Maybe[Int] =
    var depth = 0
    var index = braceStart
    while index < stripped.length do
      stripped.charAt(index) match
        case '{' => depth += 1
        case '}' =>
          depth -= 1
          if depth == 0 then return Present(index)
        case _ => ()
      index += 1
    Absent

  private def meetsNoiseFloor(keyword: String, body: String): Boolean =
    if keyword == "enum" then topLevelEnumConstantCount(body) >= 3
    else body.replaceAll("\\s+", " ").trim.length >= 120

  private def topLevelEnumConstantCount(body: String): Int =
    val constantsRegionEnd = body.indexWhere(_ == ';')
    val region             = if constantsRegionEnd >= 0 then body.substring(0, constantsRegionEnd) else body
    var count              = 0
    var parenDepth         = 0
    var angleDepth         = 0
    var previousMeaningful = false
    region.foreach {
      case '(' => parenDepth += 1; previousMeaningful = true
      case ')' => parenDepth -= 1; previousMeaningful = true
      case '<' => angleDepth += 1; previousMeaningful = true
      case '>' => angleDepth -= 1; previousMeaningful = true
      case ',' if parenDepth == 0 && angleDepth == 0 =>
        count += 1
        previousMeaningful = false
      case ch if ch.isWhitespace => ()
      case _                     => previousMeaningful = true
    }
    if previousMeaningful then count + 1 else count

  // comparison scope: same module AND same layer — cross-module BO<->AJAX contract mirroring is
  // prescribed by the BO boundary doctrine (explicit mapping, not shared classes), so it must not compare
  def comparisonScopeKey(relativePath: String): String =
    val normalized             = relativePath.replace('\\', '/')
    val segments               = normalized.split('/').toSeq.filter(_.nonEmpty)
    val moduleRootSegmentCount = if segments.headOption.contains("tools") then 3 else 2
    val moduleRoot             = segments.take(moduleRootSegmentCount).mkString("/")
    s"$moduleRoot:${layerOf(normalized)}"

  def layerOf(normalizedPath: String): String =
    if normalizedPath.contains("/domain/") then "domain"
    else if normalizedPath.contains("/ajax/") then "ajax"
    else if normalizedPath.contains("/api/") then "api"
    else "other"
end PlacementRepoIndex
