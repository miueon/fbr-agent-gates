package com.mylocal.linter
import com.github.javaparser.GeneratedJavaParserConstants.{
  CHARACTER_LITERAL,
  CLASS,
  COMMA,
  DOT,
  ENUM,
  EOF,
  GE,
  GT,
  IDENTIFIER,
  INTERFACE,
  LBRACE,
  LE,
  LPAREN,
  LSHIFT,
  LSHIFTASSIGN,
  LT,
  NEW,
  RBRACE,
  RECORD,
  RPAREN,
  RSIGNEDSHIFT,
  RSIGNEDSHIFTASSIGN,
  RUNSIGNEDSHIFT,
  RUNSIGNEDSHIFTASSIGN,
  SEMICOLON,
  STRING_LITERAL,
  TEXT_BLOCK_CONTENT,
  TEXT_BLOCK_LITERAL
}
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.`type`.{ArrayType, ClassOrInterfaceType, Type, WildcardType}
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, EnumDeclaration, RecordDeclaration, TypeDeclaration}
import com.github.javaparser.{
  GeneratedJavaParserTokenManager,
  JavaParser,
  JavaToken,
  LineEndingProcessingProvider,
  ParserConfiguration,
  Providers,
  SimpleCharStream,
  TokenMgrException,
  TokenTypes,
  UnicodeEscapeProcessingProvider
}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

final case class LexicalToken(kind: Int, category: JavaToken.Category, text: String, beginLine: Int)

final case class LexicalFacts(tokens: Vector[LexicalToken], isLexicallyComplete: Boolean):
  lazy val identifiers: Set[String] =
    tokens.iterator.filter(_.category == JavaToken.Category.IDENTIFIER).map(_.text).toSet

  def hasIdentifier(name: String): Boolean = identifiers.contains(name)

  def hasLiteralMention(name: String): Boolean =
    name.nonEmpty && tokens.exists(token =>
      LexicalFacts.isStringLikeLiteralKind(token.kind) && LexicalFacts.containsWord(token.text, name)
    )
end LexicalFacts

object LexicalFacts:
  def isStringLikeLiteralKind(kind: Int): Boolean =
    kind == STRING_LITERAL || kind == CHARACTER_LITERAL || kind == TEXT_BLOCK_LITERAL || kind == TEXT_BLOCK_CONTENT

  private def containsWord(text: String, word: String): Boolean =
    var index       = text.indexOf(word)
    var found       = false
    var isSearching = index >= 0
    while isSearching && !found do
      val endIndex = index + word.length
      val hasClearBefore =
        index == 0 || !Character.isJavaIdentifierPart(text.charAt(index - 1))
      val hasClearAfter =
        endIndex == text.length || !Character.isJavaIdentifierPart(text.charAt(endIndex))
      found = hasClearBefore && hasClearAfter
      index = text.indexOf(word, index + 1)
      isSearching = index >= 0
    found
end LexicalFacts

final case class NestedTypeDeclarationSite(
    absolutePath: Path,
    layer: String,
    line: Int,
    simpleName: String,
    normalizedDeclaration: String,
    nestedDepth: Int,
    meetsNoiseFloor: Boolean
)

final case class TypedFieldFact(
    ownerKey: String,
    typeSimpleNames: Seq[String],
    isEntityOrModelSource: Boolean
)

final case class TypedFieldIndex(
    factsByFamily: Map[String, Vector[TypedFieldFact]],
    taintedFamilyPackages: Set[(String, String)]
):
  def ownersOf(family: String, enumSimpleName: String): Set[String] =
    factsByFamily
      .getOrElse(family, Vector.empty)
      .filter(fact => fact.isEntityOrModelSource && fact.typeSimpleNames.contains(enumSimpleName))
      .map(_.ownerKey)
      .toSet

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
  private val moduleScopePattern    = """(?:^|/)(backend|frontend|integration|library)/([^/]+)""".r
  private val skippedDirectoryNames = Set("build", "bin", "out", "dist", "tmp", "docs", "node_modules", "gradle")
  private val cache                 = mutable.Map.empty[Path, PlacementRepoIndex]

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

  def tokenize(text: String): LexicalFacts =
    val provider =
      new LineEndingProcessingProvider(new UnicodeEscapeProcessingProvider(Providers.provider(text)))
    val tokenManager = new GeneratedJavaParserTokenManager(new SimpleCharStream(provider))
    tokenManager.setYieldSupported()
    val tokens              = Vector.newBuilder[LexicalToken]
    var isLexicallyComplete = true
    var isRunning           = true
    try
      while isRunning do
        val token = tokenManager.getNextToken()
        if token.kind == EOF then isRunning = false
        else
          tokens += LexicalToken(
            token.kind,
            TokenTypes.getCategory(token.kind),
            token.image,
            token.beginLine
          )
    catch case _: TokenMgrException => isLexicallyComplete = false
    finally
      val _ = Result.catching[Throwable](provider.close())
    LexicalFacts(tokens.result(), isLexicallyComplete)
  end tokenize

  private def build(root: Path): PlacementRepoIndex =
    val identifierFiles = Vector.newBuilder[(Path, Set[String])]
    val bindTargetSites = Vector.newBuilder[(Path, Set[String])]
    val nestedSites     = mutable.Map.empty[String, Vector[NestedTypeDeclarationSite]]
    walkJavaFiles(root).foreach { file =>
      Result.catching[Throwable](Files.readString(file)).toMaybe.foreach { text =>
        val facts = tokenize(text)
        identifierFiles += ((file, facts.identifiers))
        val boundNames = extractBindTargetNames(facts.tokens)
        if boundNames.nonEmpty then bindTargetSites += ((file, boundNames))
        extractNestedDeclarations(facts.tokens).foreach { declaration =>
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

  private final case class ExtractedDeclaration(
      simpleName: String,
      normalizedDeclaration: String,
      nestedDepth: Int,
      line: Int,
      meetsNoiseFloor: Boolean
  )

  private def extractBindTargetNames(tokens: Vector[LexicalToken]): Set[String] =
    val boundNames = Set.newBuilder[String]
    var index      = 0
    while index < tokens.length do
      val token = tokens(index)
      if token.kind == IDENTIFIER && token.text == "bind" && (index == 0 || tokens(index - 1).kind != DOT) then
        boundNameAt(tokens, index).foreach(boundNames += _)
      index += 1
    boundNames.result()

  private def boundNameAt(tokens: Vector[LexicalToken], bindIndex: Int): Maybe[String] =
    def at(offset: Int): Maybe[LexicalToken] =
      val tokenIndex = bindIndex + offset
      if tokenIndex < tokens.length then Present(tokens(tokenIndex)) else Absent
    (at(1), at(2), at(3), at(4)) match
      case (Present(openParen), Present(first), Present(second), third)
          if openParen.kind == LPAREN && first.kind == NEW && second.kind == IDENTIFIER =>
        third match
          case Present(token) if token.kind == DOT => Absent
          case _                                   => Present(second.text)
      case (Present(openParen), Present(first), Present(second), Present(third))
          if openParen.kind == LPAREN && first.kind == IDENTIFIER && second.kind == DOT &&
            third.kind == CLASS =>
        Present(first.text)
      case _ => Absent

  private def extractNestedDeclarations(tokens: Vector[LexicalToken]): Seq[ExtractedDeclaration] =
    val braceDepths = tokens.scanLeft(0) { (depth, token) =>
      token.kind match
        case LBRACE => depth + 1
        case RBRACE => depth - 1
        case _      => depth
    }
    tokens.indices.toSeq.flatMap { index =>
      declarationHeaderAt(tokens, index).flatMap { (keyword, simpleName) =>
        openingBraceIndex(tokens, index).flatMap { braceStart =>
          matchingBraceEnd(tokens, braceStart).map { bodyEnd =>
            val bodyTokens = tokens.slice(braceStart + 1, bodyEnd)
            val bodyTexts  = bodyTokens.map(effectiveTokenText)
            ExtractedDeclaration(
              simpleName = simpleName,
              normalizedDeclaration = s"${keyword.text} $simpleName { ${bodyTexts.mkString(" ")} }",
              nestedDepth = braceDepths(index),
              line = keyword.beginLine,
              meetsNoiseFloor = meetsNoiseFloor(keyword.kind, bodyTokens, bodyTexts)
            )
          }
        }
      }
    }
  end extractNestedDeclarations

  private def declarationHeaderAt(
      tokens: Vector[LexicalToken],
      index: Int
  ): Maybe[(LexicalToken, String)] =
    val keyword = tokens(index)
    if (keyword.kind == ENUM || keyword.kind == CLASS || keyword.kind == INTERFACE || keyword.kind == RECORD) &&
      index + 1 < tokens.length && tokens(index + 1).category == JavaToken.Category.IDENTIFIER
    then Present((keyword, tokens(index + 1).text))
    else Absent

  // a declaration header must reach its opening brace without a statement separator in between
  private def openingBraceIndex(tokens: Vector[LexicalToken], headerIndex: Int): Maybe[Int] =
    var index              = headerIndex + 2
    var result: Maybe[Int] = Absent
    var isSearching        = true
    while isSearching && index < tokens.length do
      tokens(index).kind match
        case LBRACE =>
          result = Present(index)
          isSearching = false
        case SEMICOLON => isSearching = false
        case _         => ()
      index += 1
    result

  private def matchingBraceEnd(tokens: Vector[LexicalToken], braceStart: Int): Maybe[Int] =
    var depth              = 0
    var index              = braceStart
    var result: Maybe[Int] = Absent
    var isSearching        = true
    while isSearching && index < tokens.length do
      tokens(index).kind match
        case LBRACE => depth += 1
        case RBRACE =>
          depth -= 1
          if depth == 0 then
            result = Present(index)
            isSearching = false
        case _ => ()
      index += 1
    result

  private def effectiveTokenText(token: LexicalToken): String =
    if token.kind == CHARACTER_LITERAL then "''"
    else if LexicalFacts.isStringLikeLiteralKind(token.kind) then "\"\""
    else token.text

  private def meetsNoiseFloor(
      keywordKind: Int,
      bodyTokens: Vector[LexicalToken],
      bodyTexts: Vector[String]
  ): Boolean =
    if keywordKind == ENUM then topLevelEnumConstantCount(bodyTokens) >= 3
    else bodyTexts.foldLeft(0)(_ + _.length) >= 120

  private def topLevelEnumConstantCount(bodyTokens: Vector[LexicalToken]): Int =
    var count              = 0
    var parenDepth         = 0
    var angleDepth         = 0
    var braceDepth         = 0
    var previousMeaningful = false
    var isRunning          = true
    var index              = 0
    while isRunning && index < bodyTokens.length do
      val token = bodyTokens(index)
      token.kind match
        case SEMICOLON if braceDepth == 0 => isRunning = false
        case LBRACE =>
          braceDepth += 1
          previousMeaningful = true
        case RBRACE =>
          braceDepth -= 1
          previousMeaningful = true
        case LPAREN =>
          parenDepth += 1
          previousMeaningful = true
        case RPAREN =>
          parenDepth -= 1
          previousMeaningful = true
        case COMMA if parenDepth == 0 && angleDepth == 0 && braceDepth == 0 =>
          count += 1
          previousMeaningful = false
        case kind if angleTokenKinds.contains(kind) =>
          angleDepth += token.text.count(_ == '<') - token.text.count(_ == '>')
          previousMeaningful = true
        case _ => previousMeaningful = true
      end match
      index += 1
    end while
    if previousMeaningful then count + 1 else count
  end topLevelEnumConstantCount

  private val angleTokenKinds =
    Set(LT, GT, LE, GE, LSHIFT, LSHIFTASSIGN, RSIGNEDSHIFT, RSIGNEDSHIFTASSIGN, RUNSIGNEDSHIFT, RUNSIGNEDSHIFTASSIGN)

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

  def familyKey(path: Path): Maybe[String] =
    bindScopeKey(path).map { key =>
      key.split('/').toSeq match
        case Seq(top, module) =>
          s"$top/${module.stripSuffix("-interface").stripSuffix("-api")}"
        case _ => key
    }

  def typedFieldIndex(root: Path): TypedFieldIndex =
    typedFieldIndexCache.synchronized(typedFieldIndexCache.getOrElseUpdate(root, buildTypedFieldIndex(root)))

  private val typedFieldIndexCache = mutable.Map.empty[Path, TypedFieldIndex]

  private final case class RawTypedField(
      ownerKey: String,
      typeReferences: Seq[(String, Boolean)],
      isEntityOrModelSource: Boolean
  )

  private final case class TypedFieldFileSummary(
      family: String,
      packageName: String,
      declaredTypeNames: Set[String],
      fields: Seq[RawTypedField]
  )

  private val javaLangTypeNames = Set(
    "Boolean",
    "Byte",
    "Character",
    "Class",
    "Comparable",
    "Double",
    "Enum",
    "Error",
    "Exception",
    "Float",
    "Integer",
    "Iterable",
    "Long",
    "Math",
    "Number",
    "Object",
    "Runnable",
    "RuntimeException",
    "Short",
    "String",
    "StringBuffer",
    "StringBuilder",
    "System",
    "Throwable"
  )

  private def buildTypedFieldIndex(root: Path): TypedFieldIndex =
    val parser    = new JavaParser(new ParserConfiguration())
    val summaries = mutable.ArrayBuffer.empty[TypedFieldFileSummary]
    walkJavaFiles(root).foreach { file =>
      familyKey(file).foreach { family =>
        Result.catching[Throwable](Files.readString(file)).toMaybe.foreach { text =>
          parser.parse(text).getResult.toMaybe.foreach { compilationUnit =>
            summaries += typedFieldSummary(root, file, family, compilationUnit)
          }
        }
      }
    }
    val frozen = summaries.toSeq
    val declaredByFamily = frozen.groupBy(_.family).map { (family, familySummaries) =>
      family -> familySummaries.flatMap(_.declaredTypeNames).toSet
    }
    val taintedFamilyPackages = frozen
      .filter { summary =>
        val declared = declaredByFamily.getOrElse(summary.family, Set.empty)
        summary.fields.exists { field =>
          field.isEntityOrModelSource && field.typeReferences.exists { (simpleName, isBound) =>
            !isBound && !javaLangTypeNames.contains(simpleName) && !declared.contains(simpleName)
          }
        }
      }
      .map(summary => (summary.family, summary.packageName))
      .toSet
    val factsByFamily = frozen.groupBy(_.family).map { (family, familySummaries) =>
      family -> familySummaries
        .flatMap(_.fields)
        .map(raw => TypedFieldFact(raw.ownerKey, raw.typeReferences.map(_._1), raw.isEntityOrModelSource))
        .toVector
    }
    TypedFieldIndex(factsByFamily, taintedFamilyPackages)
  end buildTypedFieldIndex

  private def typedFieldSummary(
      root: Path,
      file: Path,
      family: String,
      compilationUnit: com.github.javaparser.ast.CompilationUnit
  ): TypedFieldFileSummary =
    val declaredTypeNames =
      compilationUnit.findAll(classOf[TypeDeclaration[?]]).asScala.map(_.getNameAsString).toSet
    val imports           = compilationUnit.getImports.asScala.toSeq
    val singleBoundNames  = imports.filterNot(_.isAsterisk).map(_.getNameAsString.split('.').last).toSet
    val hasWildcardImport = imports.exists(_.isAsterisk)
    val packageName       = currentPackageName(compilationUnit)
    val packageSegments   = packageName.split('.').toSeq.filter(_.nonEmpty)
    val displayPath       = root.relativize(file).toString
    val isEntityOrModelSource = isProductionJavaOrFixturePath(displayPath) &&
      !packageSegments.contains("service") && !packageSegments.contains("repository")
    def isBound(simpleName: String, isWrittenQualified: Boolean): Boolean =
      isWrittenQualified || singleBoundNames.contains(simpleName) || hasWildcardImport
    def references(tpe: Type): Seq[(String, Boolean)] =
      tpe match
        case classType: ClassOrInterfaceType =>
          val simpleName = classType.getNameAsString
          Seq((simpleName, isBound(simpleName, classType.getScope.toMaybe.nonEmpty))) ++
            classType.getTypeArguments.toMaybe.toChunk.flatMap(_.asScala).flatMap(references)
        case arrayType: ArrayType =>
          references(arrayType.getComponentType)
        case wildcardType: WildcardType =>
          wildcardType.getExtendedType.toMaybe.toChunk.flatMap(references) ++
            wildcardType.getSuperType.toMaybe.toChunk.flatMap(references)
        case _ => Nil
    val fields = compilationUnit.findAll(classOf[TypeDeclaration[?]]).asScala.toSeq.flatMap { declaration =>
      val ownerKey = typedFieldOwnerKey(compilationUnit, declaration)
      declaration match
        case classDeclaration: ClassOrInterfaceDeclaration =>
          classDeclaration.getFields.asScala.toSeq
            .map(field => RawTypedField(ownerKey, references(field.getElementType), isEntityOrModelSource))
        case enumDeclaration: EnumDeclaration =>
          enumDeclaration.getFields.asScala.toSeq
            .map(field => RawTypedField(ownerKey, references(field.getElementType), isEntityOrModelSource))
        case recordDeclaration: RecordDeclaration =>
          recordDeclaration.getParameters.asScala.toSeq
            .map(parameter => RawTypedField(ownerKey, references(parameter.getType), isEntityOrModelSource))
        case _ => Nil
    }
    TypedFieldFileSummary(family, packageName, declaredTypeNames, fields)
  end typedFieldSummary

  private def typedFieldOwnerKey(
      compilationUnit: com.github.javaparser.ast.CompilationUnit,
      declaration: TypeDeclaration[?]
  ): String =
    var outermost: TypeDeclaration[?] = declaration
    var current: Maybe[Node]          = maybeFromOptional(declaration.getParentNode)
    while current.nonEmpty do
      current match
        case Present(parentType: TypeDeclaration[?]) =>
          outermost = parentType
          current = maybeFromOptional(parentType.getParentNode)
        case Present(otherNode) =>
          current = maybeFromOptional(otherNode.getParentNode)
        case Absent => ()
    val packageName = currentPackageName(compilationUnit)
    if packageName.isEmpty then outermost.getNameAsString
    else s"$packageName.${outermost.getNameAsString}"
end PlacementRepoIndex
