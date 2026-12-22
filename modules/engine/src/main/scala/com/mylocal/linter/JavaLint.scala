package com.mylocal.linter

import cats.effect.IO
import cats.effect.std.Semaphore
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.github.javaparser.JavaParser
import com.github.javaparser.ParserConfiguration
import com.github.javaparser.ast.Modifier
import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.body.ClassOrInterfaceDeclaration
import com.github.javaparser.ast.body.ConstructorDeclaration
import com.github.javaparser.ast.body.EnumConstantDeclaration
import com.github.javaparser.ast.body.EnumDeclaration
import com.github.javaparser.ast.body.FieldDeclaration
import com.github.javaparser.ast.body.MethodDeclaration
import com.github.javaparser.ast.body.Parameter
import com.github.javaparser.ast.body.RecordDeclaration
import com.github.javaparser.ast.body.TypeDeclaration
import com.github.javaparser.ast.body.VariableDeclarator
import com.github.javaparser.ast.expr.AnnotationExpr
import com.github.javaparser.ast.expr.AssignExpr
import com.github.javaparser.ast.expr.BinaryExpr
import com.github.javaparser.ast.expr.CastExpr
import com.github.javaparser.ast.expr.ClassExpr
import com.github.javaparser.ast.expr.ConditionalExpr
import com.github.javaparser.ast.expr.EnclosedExpr
import com.github.javaparser.ast.expr.Expression
import com.github.javaparser.ast.expr.FieldAccessExpr
import com.github.javaparser.ast.expr.IntegerLiteralExpr
import com.github.javaparser.ast.expr.LambdaExpr
import com.github.javaparser.ast.expr.LiteralExpr
import com.github.javaparser.ast.expr.LiteralStringValueExpr
import com.github.javaparser.ast.expr.MethodCallExpr
import com.github.javaparser.ast.expr.MethodReferenceExpr
import com.github.javaparser.ast.expr.NameExpr
import com.github.javaparser.ast.expr.NormalAnnotationExpr
import com.github.javaparser.ast.expr.NullLiteralExpr
import com.github.javaparser.ast.expr.StringLiteralExpr
import com.github.javaparser.ast.expr.SwitchExpr
import com.github.javaparser.ast.expr.TextBlockLiteralExpr
import com.github.javaparser.ast.expr.ObjectCreationExpr
import com.github.javaparser.ast.expr.UnaryExpr
import com.github.javaparser.ast.expr.VariableDeclarationExpr
import com.github.javaparser.ast.stmt.BlockStmt
import com.github.javaparser.ast.stmt.DoStmt
import com.github.javaparser.ast.stmt.ExpressionStmt
import com.github.javaparser.ast.stmt.ForEachStmt
import com.github.javaparser.ast.stmt.ForStmt
import com.github.javaparser.ast.stmt.IfStmt
import com.github.javaparser.ast.stmt.ReturnStmt
import com.github.javaparser.ast.stmt.Statement
import com.github.javaparser.ast.stmt.SwitchEntry
import com.github.javaparser.ast.stmt.SwitchStmt
import com.github.javaparser.ast.stmt.ThrowStmt
import com.github.javaparser.ast.stmt.TryStmt
import com.github.javaparser.ast.stmt.WhileStmt
import com.github.javaparser.ast.`type`.ClassOrInterfaceType
import com.github.javaparser.ast.`type`.Type
import com.github.javaparser.symbolsolver.JavaSymbolSolver
import com.github.javaparser.symbolsolver.javaparsermodel.declarations.JavaParserFieldDeclaration
import com.github.javaparser.symbolsolver.javaparsermodel.declarations.JavaParserMethodDeclaration
import com.github.javaparser.symbolsolver.resolution.typesolvers.CombinedTypeSolver
import com.github.javaparser.symbolsolver.resolution.typesolvers.JarTypeSolver
import com.github.javaparser.symbolsolver.resolution.typesolvers.JavaParserTypeSolver
import com.github.javaparser.symbolsolver.resolution.typesolvers.ReflectionTypeSolver
import com.github.javaparser.resolution.declarations.ResolvedEnumConstantDeclaration
import com.github.javaparser.resolution.declarations.ResolvedFieldDeclaration
import com.github.javaparser.resolution.declarations.ResolvedMethodDeclaration
import com.github.javaparser.resolution.declarations.ResolvedValueDeclaration
import com.mylocal.tooling.ExternalClasspathResolver
import com.mylocal.tooling.LintFinding
import com.mylocal.tooling.RepoMetadata
import com.mylocal.tooling.RepoModule
import com.mylocal.tooling.RuleFilter
import com.mylocal.tooling.ScanCliOptions
import com.mylocal.tooling.ScanReport
import java.nio.file.FileVisitResult
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import java.nio.file.SimpleFileVisitor
import java.nio.file.attribute.BasicFileAttributes
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Try

private enum JavaLintPhase:
  case SyntaxOnly, Semantic

private enum JavaLintAstNeed:
  case MethodCalls, MethodDeclarations, FieldDeclarations, ReturnStatements, Assignments

private final case class JavaLintContext(
  root: Path,
  displayPath: String,
  absolutePath: Path,
  module: RepoModule
)

private final case class JavaLintRule(
  id: String,
  description: String,
  phase: JavaLintPhase,
  needs: Set[JavaLintAstNeed],
  aliases: Set[String] = Set.empty,
  applicable: JavaLintContext => Boolean = _ => true,
  scan: (JavaLintContext, JavaLintFileIndex, Option[JavaLintSemanticMemo]) => Seq[LintFinding]
)

private final case class JavaLintFileIndex(
  compilationUnit: CompilationUnit,
  methodCalls: Seq[MethodCallExpr],
  methodDeclarations: Seq[MethodDeclaration],
  fieldDeclarations: Seq[FieldDeclaration],
  returnStatements: Seq[ReturnStmt],
  assignmentExpressions: Seq[AssignExpr],
  packageName: String
)

private final case class PreparedFileScan(
  context: JavaLintContext,
  rules: Seq[JavaLintRule],
  needs: Set[JavaLintAstNeed]
)

private final case class SemanticModuleScan(
  module: RepoModule,
  fileScans: Seq[PreparedFileScan],
  sourceRoots: Seq[Path],
  externalClasspath: Seq[Path]
)

private final case class ModuleSemanticEnv(
  module: RepoModule,
  parser: JavaParser,
  typeSolver: CombinedTypeSolver
)

private final case class FileScanResult(
  findings: Seq[LintFinding],
  errors: Seq[String]
):
  def combine(other: FileScanResult): FileScanResult =
    FileScanResult(findings ++ other.findings, errors ++ other.errors)

object FileScanResult:
  val empty = FileScanResult(Nil, Nil)

private final case class PreparedScan(
  errors: Seq[String],
  syntaxFileScans: Seq[PreparedFileScan],
  semanticModuleScans: Seq[SemanticModuleScan],
  syntaxMaxWorkers: Int,
  semanticMaxWorkers: Int,
  incompleteSemanticExecution: List[String]
)

private final case class StreamMethodCallAnalysis(
  call: MethodCallExpr,
  isStreamCall: Boolean,
  isAdjacentMap: Boolean,
  isAdjacentFilter: Boolean,
  isOutermostMapOrFilter: Boolean,
  contiguousMapFilterStageCount: Int,
  isCollectorsToListCollect: Boolean
)

private enum AnnotationOwnedValidationKind:
  case NullCheck, BlankCheck, EmptyCheck

private enum ContainerNamingKind:
  case Optional, Map, Collection

private final case class AnnotatedFieldContract(
  topLevelOwnerQualifiedName: String,
  ownerQualifiedName: String,
  fieldName: String,
  annotationNames: Set[String],
  sizeMin: Option[Int],
  topLevelAnnotationNames: Set[String],
  ownerDisplayName: String
):
  def hasNotNull: Boolean = annotationNames.contains("NotNull")
  def hasNotBlank: Boolean = annotationNames.contains("NotBlank")
  def hasMinSize: Boolean = sizeMin.exists(_ >= 1)
  def isRequestOwned: Boolean =
    val simpleName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    simpleName.endsWith("Request") || simpleName.endsWith("AJAXRequest")

  def isDtoOwned: Boolean =
    val simpleName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    dtoContractSuffixes.exists(simpleName.endsWith)

  def isDomainEntityOwned: Boolean =
    topLevelAnnotationNames.contains("Table") || topLevelAnnotationNames.contains("Collection")

  def isLiteralAssignmentOwned: Boolean =
    isDtoOwned || isDomainEntityOwned

  def supports(kind: AnnotationOwnedValidationKind): Boolean =
    kind match
      case AnnotationOwnedValidationKind.NullCheck => hasNotNull
      case AnnotationOwnedValidationKind.BlankCheck => hasNotNull && hasNotBlank
      case AnnotationOwnedValidationKind.EmptyCheck => hasMinSize

  // trusted executable annotation contract source: deserialized DTO/API/message beans whose @NotNull is enforced by framework deserialization
  def isTrustedContractSource: Boolean = isDtoOwned

  def originLabel: String = s"$ownerDisplayName.$fieldName"

  def ownerSummary: String =
    val simpleOwnerName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    s"$simpleOwnerName.$fieldName"

private final case class AnnotationOwnedValidationMatch(
  lineNode: Node,
  ownerLabel: String,
  dedupKey: String,
  kinds: Set[AnnotationOwnedValidationKind]
)

private enum AnnotationContractViolationKind:
  case NullAssignment, BlankLiteralAssignment, EmptyCollectionAssignment

private final case class AnnotationContractViolatingAssignmentMatch(
  lineNode: Node,
  fieldContract: AnnotatedFieldContract,
  kind: AnnotationContractViolationKind
)

private final case class ContainerNamingMatch(
  lineNode: Node,
  variableName: String,
  typeDescription: String,
  kind: ContainerNamingKind,
  ownerLabel: String,
  expectation: String
)

private final case class MapKeyDimension(words: Seq[String]):
  private def capitalize(word: String): String =
    if word.isEmpty then word
    else if word.forall(_.isUpper) then word
    else s"${word.head.toUpper}${word.tail}"

  def compactName: String =
    words.map(capitalize).mkString

  def displayName: String =
    compactName.headOption.map(head => s"${head.toLower}${compactName.tail}").getOrElse(compactName)

private final case class SqlStringAnalysis(
  textFragments: Seq[String] = Nil,
  hasManualPlaceholderText: Boolean = false,
  hasTableNameReflection: Boolean = false
):
  def combine(other: SqlStringAnalysis): SqlStringAnalysis =
    SqlStringAnalysis(
      textFragments = textFragments ++ other.textFragments,
      hasManualPlaceholderText = hasManualPlaceholderText || other.hasManualPlaceholderText,
      hasTableNameReflection = hasTableNameReflection || other.hasTableNameReflection
    )

  def sqlText: String = textFragments.mkString

object SqlStringAnalysis:
  val empty = SqlStringAnalysis()

private final case class MethodSqlContext(
  localVariableInitializers: Map[String, Seq[(Int, Expression)]],
  stringBuilderInitializers: Map[String, (Int, Option[Expression])],
  stringBuilderAppends: Map[String, Seq[(Int, Expression)]]
)

private final case class SqlCallExtraction(
  call: MethodCallExpr,
  sqlAnalysis: SqlStringAnalysis
)

private final case class EnumConverterMatch(
  lineNode: Node,
  sourceExpression: Expression,
  targetEnumOwner: String,
  defaultExpression: Option[Expression] = None
)

private final case class RedundantEnumConverterNullGuardMatch(
  lineNode: Node,
  sourceExpression: Expression
)

private final case class NotNullEnumConverterNullableMatch(
  lineNode: Node,
  sourceExpression: Expression,
  targetEnumOwner: String,
  originLabels: Seq[String]
)

private final case class NullLiftMatch(
  lineNode: Node,
  sourceExpression: Expression
)

private final case class CollectionNullEmptyMatch(
  lineNode: Node,
  collectionExpression: Expression,
  preferMethod: String
)

private final case class SafeListMatch(
  lineNode: Node,
  listExpression: Expression
)

private final case class BoundaryDtoTypeMatch(
  lineNode: Node,
  dtoTypeName: String,
  boundaryLabel: String,
  expectation: String
)

private final case class SerializedContractName(
  lineNode: Node,
  ownerName: String,
  javaName: String,
  serializedName: String,
  annotationName: String
)

private val validationLambdaMethodNames = Set("filter", "peek", "forEach", "allMatch", "anyMatch", "noneMatch")
private val webserviceHttpMethodAnnotations = Set("GET", "POST", "PUT", "DELETE", "PATCH")
private val irregularPluralNames = Set("people", "children", "men", "women", "teeth", "feet", "data", "media", "criteria")
private val singularSWordAllowlist = Set("business", "status", "bonus", "glass", "class", "address")
private val listContractDtoSuffixes = Seq("AJAXRequest", "AJAXResponse", "Request", "Response", "View")
private val dtoContractSuffixes = listContractDtoSuffixes ++ Seq("Message")
private val requestResponseContractSuffixes = Seq("AJAXRequest", "AJAXResponse", "Request", "Response")
private val mapKeyDimensionTokens = Set("id", "key", "code", "uuid", "guid", "name", "type", "status", "number", "no", "time", "date")
private val accessorLikePrefixes = Seq("get", "find", "load", "list", "fetch", "select")

private def qualifiedClassName(packageName: String, className: String): String =
  Option.when(packageName.nonEmpty)(s"$packageName.$className").getOrElse(className)

private def nestedOwnerQualifiedName(packageName: String, qualifiedName: String): Option[String] =
  val prefix = Option.when(packageName.nonEmpty)(s"$packageName.").getOrElse("")
  val relativeName = qualifiedName.stripPrefix(prefix)
  val relativeParts = relativeName.split('.').toList

  relativeParts match
    case owner :: _ :: _ =>
      Some(qualifiedClassName(packageName, owner))
    case _ =>
      None

private def looksLikeStreamType(typeName: String): Boolean =
  typeName.startsWith("java.util.stream.") || typeName.contains("java.util.stream.")

private def isMapOrFilterCall(call: MethodCallExpr): Boolean =
  call.getNameAsString == "map" || call.getNameAsString == "filter"

private def parentMapOrFilterCall(call: MethodCallExpr): Option[MethodCallExpr] =
  call.getParentNode.toScala.collect {
    case parentCall: MethodCallExpr
        if isMapOrFilterCall(parentCall) && parentCall.getScope.toScala.contains(call) =>
      parentCall
  }

private def contiguousMapFilterStageCount(call: MethodCallExpr): Int =
  Iterator
    .iterate(Option(call))(
      _.flatMap(_.getScope.toScala.collect { case nestedCall: MethodCallExpr if isMapOrFilterCall(nestedCall) => nestedCall })
    )
    .takeWhile(_.nonEmpty)
    .size

private def streamRootText(call: MethodCallExpr): Option[String] =
  call.getScope.toScala.map {
    case nestedCall: MethodCallExpr => streamRootText(nestedCall).getOrElse(nestedCall.toString)
    case other => other.toString
  }

private def isCollectorsToListCall(expression: Expression): Boolean =
  expression match
    case methodCall: MethodCallExpr =>
      methodCall.getNameAsString == "toList" &&
      methodCall.getScope.toScala.exists(scope => scope.toString == "Collectors" || scope.toString.endsWith(".Collectors"))
    case _ =>
      false

private val streamRelevantMethodNames = Set("map", "filter", "collect")

private final class JavaLintSemanticMemo(fileIndex: JavaLintFileIndex, provenanceEngine: JavaLint.NonNullProvenanceEngine):
  private val resolvedMethodOwnerCache = mutable.Map.empty[MethodCallExpr, Option[String]]
  private val typeDescriptionCache = mutable.Map.empty[Expression, Option[String]]
  private val crossDtoNestedOwnerCache = mutable.Map.empty[FieldDeclaration, Option[String]]
  private val privateHelperAnalysisCache = mutable.Map.empty[ClassOrInterfaceDeclaration, PrivateHelperTopology.Analysis]

  // trusted @NotNull provenance query shared by every provenance-consuming rule
  def provenanceOf(expression: Expression): NullProvenance = provenanceEngine.provenanceOf(expression)

  def parameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
    provenanceEngine.parameterProvenance(method, parameterIndex)

  def resolvedMethodOwner(call: MethodCallExpr): Option[String] =
    resolvedMethodOwnerCache.getOrElseUpdate(
      call,
      Try(call.resolve().declaringType().getQualifiedName).toOption
    )

  def typeDescription(expression: Expression): Option[String] =
    typeDescriptionCache.getOrElseUpdate(
      expression,
      Try(expression.calculateResolvedType()).toOption.map(resolvedType =>
        Try(resolvedType.describe()).toOption.getOrElse(resolvedType.toString)
      )
    )

  def crossDtoNestedOwnerQualifiedName(field: FieldDeclaration): Option[String] =
    crossDtoNestedOwnerCache.getOrElseUpdate(
      field,
      Try(field.getElementType.resolve()).toOption
        .filter(_.isReferenceType)
        .flatMap(_.asReferenceType().getTypeDeclaration.toScala)
        .flatMap { declaration =>
          Option.when(declaration.getPackageName.startsWith("app.")) {
            nestedOwnerQualifiedName(declaration.getPackageName, declaration.getQualifiedName)
          }.flatten
        }
    )

  def privateHelperAnalysis(typeDecl: ClassOrInterfaceDeclaration): PrivateHelperTopology.Analysis =
    privateHelperAnalysisCache.getOrElseUpdate(typeDecl, PrivateHelperTopology.analyze(typeDecl))

  def looksLikeStreamCall(call: MethodCallExpr): Boolean =
    resolvedMethodOwner(call).exists(looksLikeStreamType) ||
    call.getScope.toScala.exists(scope => typeDescription(scope).exists(looksLikeStreamType)) ||
    call.toString.contains(".stream()") ||
    streamRootText(call).exists(rootText =>
      rootText.contains(".stream(") ||
      rootText.matches(""".*\bStream\.(of|concat|iterate|generate|empty)\s*\(.*""")
    )

  lazy val streamMethodCallAnalyses: Seq[StreamMethodCallAnalysis] =
    fileIndex.methodCalls.collect {
      case call if streamRelevantMethodNames.contains(call.getNameAsString) =>
        val isStream = looksLikeStreamCall(call)
        val scopeMethodCall = call.getScope.toScala.collect { case innerCall: MethodCallExpr => innerCall }
        StreamMethodCallAnalysis(
          call = call,
          isStreamCall = isStream,
          isAdjacentMap = call.getNameAsString == "map" && scopeMethodCall.exists(_.getNameAsString == "map") && isStream,
          isAdjacentFilter = call.getNameAsString == "filter" && scopeMethodCall.exists(_.getNameAsString == "filter") && isStream,
          isOutermostMapOrFilter = isMapOrFilterCall(call) && parentMapOrFilterCall(call).isEmpty,
          contiguousMapFilterStageCount = Option.when(isMapOrFilterCall(call))(contiguousMapFilterStageCount(call)).getOrElse(0),
          isCollectorsToListCollect =
            call.getNameAsString == "collect" &&
            call.getArguments.size() == 1 &&
            isCollectorsToListCall(call.getArgument(0)) &&
            isStream
        )
    }

// tiny must-analysis lattice for trusted @NotNull provenance: NotProven is the conservative fallback for enforcement
private sealed trait NullProvenance:
  def isProven: Boolean

  def join(other: NullProvenance): NullProvenance

private object NullProvenance:
  final case class ProvenNonNull(originLabels: Vector[String]) extends NullProvenance:
    def isProven: Boolean = true

    def join(other: NullProvenance): NullProvenance = other match
      case ProvenNonNull(otherOrigins) => ProvenNonNull((originLabels ++ otherOrigins).distinct)
      case NotProven                   => NotProven

  case object NotProven extends NullProvenance:
    def isProven: Boolean = false

    def join(other: NullProvenance): NullProvenance = this

  def joinAll(values: Seq[NullProvenance]): NullProvenance =
    if values.isEmpty then NotProven
    else values.reduce(_.join(_))

private object PrivateHelperTopology:
  final case class MisplacedHelper(helper: MethodDeclaration, ownerGroup: String, separators: Seq[MethodDeclaration])
  final case class Analysis(misplaced: Seq[MisplacedHelper], orphans: Seq[MethodDeclaration])

  def analyze(typeDecl: ClassOrInterfaceDeclaration): Analysis =
    val memberMethods: Seq[(MethodDeclaration, Int)] =
      typeDecl.getMembers.asScala.toSeq.zipWithIndex.collect { case (method: MethodDeclaration, index) => (method, index) }
    val methodGroups: Map[String, Seq[(MethodDeclaration, Int)]] = memberMethods.groupBy(_._1.getNameAsString)
    val (entrypointGroups, helperGroups) =
      methodGroups.partition((_, members) => members.exists((method, _) => !isPrivateMethod(method)))

    val entrypointGroupOf: Map[MethodDeclaration, String] =
      entrypointGroups.flatMap((name, members) => members.map((method, _) => method -> name))

    val callEdges: Seq[(Option[MethodDeclaration], MethodDeclaration)] =
      (typeDecl.findAll(classOf[MethodCallExpr]).asScala.toSeq ++ typeDecl.findAll(classOf[MethodReferenceExpr]).asScala.toSeq)
        .flatMap(expr => resolvedTargetIn(expr, typeDecl).map(target => (callerMethodIn(expr, typeDecl), target)))

    val callerEvidence: Set[MethodDeclaration] = callEdges.map(_._2).toSet
    val callersOf: Map[MethodDeclaration, Set[MethodDeclaration]] =
      callEdges.foldLeft(Map.empty[MethodDeclaration, Set[MethodDeclaration]]) {
        case (acc, (Some(caller), target)) => acc.updated(target, acc.getOrElse(target, Set.empty) + caller)
        case (acc, _)                      => acc
      }

    def entrypointGroupsReaching(helper: MethodDeclaration): Set[String] =
      val owners = mutable.Set.empty[String]
      val visited = mutable.Set.empty[MethodDeclaration]
      val pending = mutable.Queue.empty[MethodDeclaration]
      pending ++= callersOf.getOrElse(helper, Set.empty)
      while pending.nonEmpty do
        val method = pending.dequeue()
        if !visited.contains(method) then
          visited += method
          entrypointGroupOf.get(method) match
            case Some(group) => owners += group
            case None        => pending ++= callersOf.getOrElse(method, Set.empty)
      owners.toSet

    val orphans =
      helperGroups.values.flatten
        .map((method, _) => method)
        .filterNot(callerEvidence.contains)
        .toSeq
        .sortBy(_.getRange.map(_.begin.line).orElse(-1))

    val entrypointSpans: Map[String, (Int, Int)] =
      entrypointGroups.view.mapValues(members =>
        val positions = members.map(_._2)
        (positions.min, positions.max)
      ).toMap

    val misplaced =
      helperGroups.toSeq.flatMap((helperName, members) =>
        val ownerSets = members.map((method, _) => entrypointGroupsReaching(method))
        val ownerCandidates = ownerSets.filter(_.size == 1).map(_.head).distinct
        val exclusiveOwner =
          Option.when(ownerSets.nonEmpty && ownerSets.forall(_.size == 1) && ownerCandidates.size == 1)(
            ownerCandidates.head
          )
        val helperFirst = members.map(_._2).min
        exclusiveOwner.flatMap { owner =>
          val (_, groupEnd) = entrypointSpans(owner)
          val separators = memberMethods.collect {
            case (method, position)
                if !isPrivateMethod(method) &&
                   method.getNameAsString != owner &&
                   method.getNameAsString != helperName &&
                   position > math.min(groupEnd, helperFirst) &&
                   position < math.max(groupEnd, helperFirst) =>
              method
          }
          Option.when(separators.nonEmpty)(MisplacedHelper(members.head._1, owner, separators))
        }
      )

    Analysis(
      misplaced = misplaced.sortBy(misplaced => misplaced.helper.getRange.map(_.begin.line).orElse(-1)),
      orphans = orphans
    )

  private def isPrivateMethod(method: MethodDeclaration): Boolean =
    method.getModifiers.asScala.exists(_.getKeyword == Modifier.Keyword.PRIVATE)

  private def enclosingTypeOf(node: Node): Option[TypeDeclaration[?]] =
    node.findAncestor(classOf[TypeDeclaration[?]]).toScala

  private def resolvedTargetIn(expr: Node, typeDecl: ClassOrInterfaceDeclaration): Option[MethodDeclaration] =
    val resolved = expr match
      case call: MethodCallExpr           => Try(call.resolve()).toOption
      case reference: MethodReferenceExpr => Try(reference.resolve()).toOption
      case _                              => None
    resolved
      .collect { case parsed: JavaParserMethodDeclaration => parsed.getWrappedNode }
      .filter(target => enclosingTypeOf(target).exists(_ `eq` typeDecl))
      .orElse(expr match
        case call: MethodCallExpr => unresolvedSameTypeFallback(call, typeDecl)
        case _                    => None
      )

  // JavaParser cannot resolve call sites whose argument types depend on nested lambda inference
  // (e.g. inside Collectors.mapping); when such resolution fails and the type declares exactly one
  // unambiguous same-name arity-compatible method, the unqualified call can only target that method.
  private def unresolvedSameTypeFallback(call: MethodCallExpr, typeDecl: ClassOrInterfaceDeclaration): Option[MethodDeclaration] =
    if call.getScope.isPresent then None
    else
      val candidates = typeDecl.getMethods.asScala.toSeq.filter(method =>
        method.getNameAsString == call.getNameAsString && arityCompatible(method, call))
      candidates match
        case Seq(single) => Some(single)
        case _           => None

  private def arityCompatible(method: MethodDeclaration, call: MethodCallExpr): Boolean =
    val declared = method.getParameters.size()
    val supplied = call.getArguments.size()
    val lastParameterIsVarargs = declared > 0 && method.getParameters.get(declared - 1).isVarArgs
    supplied == declared || (lastParameterIsVarargs && supplied >= declared - 1)

  private def callerMethodIn(expr: Node, typeDecl: ClassOrInterfaceDeclaration): Option[MethodDeclaration] =
    expr.findAncestor(classOf[MethodDeclaration]).toScala
      .filter(method => enclosingTypeOf(method).exists(_ `eq` typeDecl))

private final case class NestedTypeDeclarationSite(
  absolutePath: Path,
  layer: String,
  line: Int,
  simpleName: String,
  normalizedDeclaration: String,
  nestedDepth: Int,
  meetsNoiseFloor: Boolean
)

private final class PlacementRepoIndex(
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
      val matches = identifierFiles.filter((path, identifiers) => path != declaringPath && identifiers.contains(simpleName))
      val contractConsumers = matches.count((path, _) => PlacementRepoIndex.isApiContractPath(path.toString.replace('\\', '/')))
      val externalConsumers = matches.count((path, _) => {
        val p = path.toString.replace('\\', '/')
        !PlacementRepoIndex.isApiContractPath(p) && (declaringPrefix.isEmpty || !p.startsWith(declaringPrefix))
      })
      contractConsumers + externalConsumers
    else
      identifierFiles.count((path, identifiers) => path != declaringPath && identifiers.contains(simpleName))

  def moduleScopedConsumerFileCount(simpleName: String, declaringPath: Path): Int =
    PlacementRepoIndex.bindScopeKey(declaringPath) match
      case None => 0
      case Some(declaringScope) =>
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
    nestedSites.getOrElse(nestedTypeName, Vector.empty)
      .filter(site => site.nestedDepth >= 1 && site.layer == layer && site.normalizedDeclaration == normalizedDeclaration && site.absolutePath != excludingPath)

  def nestedDeclarationsIn(path: Path): Seq[NestedTypeDeclarationSite] =
    nestedSites.valuesIterator.flatMap(_.filter(site => site.absolutePath == path && site.nestedDepth >= 1)).toSeq

private object PlacementRepoIndex:
  private val identifierPattern = "[A-Za-z_$][A-Za-z0-9_$]*".r
  private val declarationHeadPattern = """\b(enum|class|record|interface)\s+([A-Za-z_$][A-Za-z0-9_$]*)""".r
  private val bindClassLiteralPattern = """(?<![.\w])bind\s*\(\s*([A-Za-z_$][A-Za-z0-9_$]*)\s*\.\s*class""".r
  private val bindConstructorPattern = """(?<![.\w])bind\s*\(\s*new\s+([A-Za-z_$][A-Za-z0-9_$]*)""".r
  private val moduleScopePattern = """(?:^|/)(backend|frontend|integration|library)/([^/]+)""".r
  private val skippedDirectoryNames = Set("build", "bin", "out", "dist", "tmp", "docs", "node_modules", "gradle")
  private val cache = mutable.Map.empty[Path, PlacementRepoIndex]

  def isApiContractPath(displayPath: String): Boolean =
    val normalizedDisplayPath = displayPath.replace('\\', '/')
    normalizedDisplayPath.matches(""".*(?:^|/)(?:backend|frontend|integration|library)/[^/]*(?:-interface|-api)/src/main/java/.*""") ||
    normalizedDisplayPath.contains("tools/fixtures/java-lint/")

  def moduleFamilyPrefix(displayPath: String): String =
    val normalized = displayPath.replace('\\', '/')
    val pattern = """(.*?/(?:backend|frontend|integration|library)/[^/]+?)(?:-interface|-api)?/""".r
    pattern.findFirstMatchIn(normalized).map(_.group(1)).getOrElse("")

  // fixture files count as one module so consumer-evidence rules stay testable without production sources
  def isCapabilityCollaboratorSource(path: String): Boolean =
    val normalized = path.replace('\\', '/')
    normalized.contains("/src/main/java/") || normalized.contains("/tools/fixtures/java-lint")

  def load(root: Path): PlacementRepoIndex =
    cache.synchronized(cache.getOrElseUpdate(root, build(root)))

  // unqualified core-ng Module.bind(...) calls are the only reliable bind evidence; qualified x.bind(...) belongs to foreign APIs
  def bindScopeKey(path: Path): Option[String] =
    val normalized = path.toString.replace('\\', '/')
    if normalized.contains("/tools/fixtures/java-lint") then Some("tools/fixtures/java-lint")
    else moduleScopePattern.findFirstMatchIn(normalized).map(matchResult => s"${matchResult.group(1)}/${matchResult.group(2)}")

  def extractBindTargetNames(stripped: String): Set[String] =
    (bindClassLiteralPattern.findAllMatchIn(stripped).map(_.group(1)) ++
      bindConstructorPattern.findAllMatchIn(stripped).map(_.group(1))).toSet

  private def build(root: Path): PlacementRepoIndex =
    val identifierFiles = Vector.newBuilder[(Path, Set[String])]
    val bindTargetSites = Vector.newBuilder[(Path, Set[String])]
    val nestedSites = mutable.Map.empty[String, Vector[NestedTypeDeclarationSite]]
    walkJavaFiles(root).foreach { file =>
      Try(Files.readString(file)).toOption.foreach { text =>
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

  def walkJavaFiles(root: Path): Seq[Path] =
    val javaFiles = mutable.ArrayBuffer.empty[Path]
    val visitor = new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
        val name = Option(dir.getFileName).map(_.toString).getOrElse("")
        if name.startsWith(".") || skippedDirectoryNames.contains(name) then FileVisitResult.SKIP_SUBTREE
        else FileVisitResult.CONTINUE
      override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
        if file.getFileName.toString.endsWith(".java") then javaFiles += file
        FileVisitResult.CONTINUE
    Try(Files.walkFileTree(root, visitor))
    javaFiles.toSeq.sortBy(_.toString)

  // masks comment and literal contents with spaces (length- and newline-preserving) so brace counting is safe
  def stripCommentsAndLiterals(text: String): String =
    val masked = new Array[Char](text.length)
    var index = 0
    var inLineComment = false
    var inBlockComment = false
    var inString = false
    var inChar = false
    while index < text.length do
      val current = text.charAt(index)
      val next = if index + 1 < text.length then Some(text.charAt(index + 1)) else None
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
          case ('/', Some('/')) =>
            inLineComment = true
            masked(index) = ' '
            masked(index + 1) = ' '
            index += 1
          case ('/', Some('*')) =>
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
      index += 1
    new String(masked)

  private final case class ExtractedDeclaration(
    simpleName: String,
    normalizedDeclaration: String,
    nestedDepth: Int,
    line: Int,
    meetsNoiseFloor: Boolean
  )

  private def extractNestedDeclarations(stripped: String): Seq[ExtractedDeclaration] =
    declarationHeadPattern.findAllMatchIn(stripped).toSeq.flatMap { headMatch =>
      val keyword = headMatch.group(1)
      val simpleName = headMatch.group(2)
      val headerStart = headMatch.start
      val braceStartOption = (headMatch.end until stripped.length).find(stripped.charAt(_) == '{')
      // a declaration header must reach its '{' without a statement separator in between
      braceStartOption
        .filter(braceStart => !stripped.substring(headMatch.end, braceStart).contains(';'))
        .flatMap { braceStart =>
          matchingBraceEnd(stripped, braceStart).map { bodyEnd =>
            val body = stripped.substring(braceStart + 1, bodyEnd)
            val depth = stripped.substring(0, headerStart).count(_ == '{') - stripped.substring(0, headerStart).count(_ == '}')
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

  private def matchingBraceEnd(stripped: String, braceStart: Int): Option[Int] =
    var depth = 0
    var index = braceStart
    while index < stripped.length do
      stripped.charAt(index) match
        case '{' => depth += 1
        case '}' =>
          depth -= 1
          if depth == 0 then return Some(index)
        case _ => ()
      index += 1
    None

  private def meetsNoiseFloor(keyword: String, body: String): Boolean =
    if keyword == "enum" then topLevelEnumConstantCount(body) >= 3
    else body.replaceAll("\\s+", " ").trim.length >= 120

  private def topLevelEnumConstantCount(body: String): Int =
    val constantsRegionEnd = body.indexWhere(_ == ';')
    val region = if constantsRegionEnd >= 0 then body.substring(0, constantsRegionEnd) else body
    var count = 0
    var parenDepth = 0
    var angleDepth = 0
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
      case _ => previousMeaningful = true
    }
    if previousMeaningful then count + 1 else count

  // comparison scope: same module AND same layer — cross-module BO<->AJAX contract mirroring is
  // prescribed by the BO boundary doctrine (explicit mapping, not shared classes), so it must not compare
  def comparisonScopeKey(relativePath: String): String =
    val normalized = relativePath.replace('\\', '/')
    val segments = normalized.split('/').toSeq.filter(_.nonEmpty)
    val moduleRootSegmentCount = if segments.headOption.contains("tools") then 3 else 2
    val moduleRoot = segments.take(moduleRootSegmentCount).mkString("/")
    s"$moduleRoot:${layerOf(normalized)}"

  def layerOf(normalizedPath: String): String =
    if normalizedPath.contains("/domain/") then "domain"
    else if normalizedPath.contains("/ajax/") then "ajax"
    else if normalizedPath.contains("/api/") then "api"
    else "other"

enum JavaLintResult:
  case Help(lines: List[String])
  case Usage(lines: List[String])
  case Completed(report: ScanReport)
  case Incomplete(diagnostics: List[String])

object JavaLint:
  private val adHocModuleName = ":adhoc"

  // demand-driven backward provenance:
  //   candidate null-sensitive sink -> operand -> local defs/aliases -> formal parameters -> production callers -> trusted @NotNull origins
  // never eagerly traces @NotNull fields forward; fails open (NotProven) on containers, polymorphism, unresolved symbols, and non-trivial transforms
  final class NonNullProvenanceEngine(
    env: ModuleSemanticEnv,
    root: Path,
    metadata: RepoMetadata
  ):
    private val parsedUnits = mutable.Map.empty[Path, Option[CompilationUnit]]
    private val fileTexts = mutable.Map.empty[Path, String]
    // JavaParser AST nodes implement structural equals/hashCode, so caches must be identity-based to stay file-scoped
    private val expressionCache = new java.util.IdentityHashMap[Expression, NullProvenance]()
    private val parameterCache = new java.util.IdentityHashMap[MethodDeclaration, mutable.Map[Int, NullProvenance]]()
    private val inProgressParameters = new java.util.IdentityHashMap[MethodDeclaration, mutable.Set[Int]]()
    private val passthroughCache = mutable.Map.empty[String, Option[Int]]
    private val candidateFilesCache = mutable.Map.empty[String, Seq[Path]]
    private var productionCallerFilesCache: Option[Seq[Path]] = None

    def provenanceOf(expression: Expression): NullProvenance =
      Option(expressionCache.get(expression)).getOrElse {
        expressionCache.put(expression, NullProvenance.NotProven)
        val computed = computeProvenance(expression)
        expressionCache.put(expression, computed)
        computed
      }

    private def computeProvenance(expression: Expression): NullProvenance =
      unwrapExpression(expression) match
        case fieldAccessExpr: FieldAccessExpr => fieldOrLocalProvenance(fieldAccessExpr)
        case nameExpr: NameExpr               => fieldOrLocalProvenance(nameExpr)
        case conditionalExpr: ConditionalExpr =>
          provenanceOf(conditionalExpr.getThenExpr).join(provenanceOf(conditionalExpr.getElseExpr))
        case castExpr: CastExpr               => provenanceOf(castExpr.getExpression)
        case methodCallExpr: MethodCallExpr   => callResultProvenance(methodCallExpr)
        case _                                => NullProvenance.NotProven

    private def fieldOrLocalProvenance(expression: Expression): NullProvenance =
      trustedFieldProvenance(expression).getOrElse(localOrParameterProvenance(expression))

    private def trustedFieldProvenance(expression: Expression): Option[NullProvenance] =
      resolvedAnnotatedFieldContract(expression)
        .filter(contract => contract.hasNotNull && contract.isTrustedContractSource)
        .map(contract => NullProvenance.ProvenNonNull(Vector(s"${contract.originLabel} (@NotNull)")))

    private def localOrParameterProvenance(expression: Expression): NullProvenance =
      val name = unwrapExpression(expression) match
        case nameExpr: NameExpr => nameExpr.getNameAsString
        case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr => fieldAccessExpr.getNameAsString
        case _ => return NullProvenance.NotProven

      expression.findAncestor(classOf[MethodDeclaration]).toScala match
        case None => NullProvenance.NotProven
        case Some(method) =>
          val resolvedLocal = unwrapExpression(expression) match
            case reference: NameExpr => Try(reference.resolve()).toOption
            case _ => None
          if resolvedLocal.isEmpty || resolvedLocal.exists(_.isField) then return NullProvenance.NotProven
          val body = method.getBody.toScala
          val parameterIndex = method.getParameters.asScala.zipWithIndex
            .collectFirst { case (parameter, index) if parameter.getNameAsString == name => index }
          val hasLocalDeclaration = body.exists(_.findAll(classOf[VariableDeclarator]).asScala.exists(_.getNameAsString == name))
          parameterIndex match
            case Some(index) if !hasLocalDeclaration =>
              val reassigned = body.exists(_.findAll(classOf[AssignExpr]).asScala.exists { assignment =>
                assignment.getTarget.isNameExpr && assignment.getTarget.asNameExpr().getNameAsString == name
              })
              if reassigned then NullProvenance.NotProven else parameterProvenance(method, index)
            // a local declaration shadowing a parameter, or a name that is neither parameter nor local, stays unproven
            case _ =>
              if hasLocalDeclaration then localNameProvenance(body, name)
              else NullProvenance.NotProven

    // flow-insensitive must-over-assignments: any declaration initializer or assignment whose right side is NotProven collapses the local
    private def localNameProvenance(bodyOpt: Option[BlockStmt], name: String): NullProvenance =
      bodyOpt match
        case None => NullProvenance.NotProven
        case Some(body) => localNameProvenance(body, name)

    private def localNameProvenance(body: BlockStmt, name: String): NullProvenance =
      val declarations = body.findAll(classOf[VariableDeclarator]).asScala.toSeq.filter(_.getNameAsString == name)
      val assignments = body.findAll(classOf[AssignExpr]).asScala.toSeq.filter { assignExpr =>
        unwrapExpression(assignExpr.getTarget) match
          case target: NameExpr => target.getNameAsString == name
          case _ => false
      }
      val compoundMutated = assignments.exists(assignExpr => assignExpr.getOperator != AssignExpr.Operator.ASSIGN)
      val loopCarried = assignments.exists(assignment =>
        assignment.findAncestor(classOf[ForStmt]).isPresent ||
          assignment.findAncestor(classOf[ForEachStmt]).isPresent ||
          assignment.findAncestor(classOf[WhileStmt]).isPresent ||
          assignment.findAncestor(classOf[DoStmt]).isPresent
      )
      if declarations.size != 1 then NullProvenance.NotProven
      else if compoundMutated || loopCarried then NullProvenance.NotProven
      else
        val declarationValues = declarations.map(declarator => declarator.getInitializer.toScala.map(provenanceOf).getOrElse(NullProvenance.NotProven))
        val assignmentValues = assignments.map(assignExpr => provenanceOf(assignExpr.getValue))
        NullProvenance.joinAll(declarationValues ++ assignmentValues)

    private def callResultProvenance(methodCallExpr: MethodCallExpr): NullProvenance =
      resolvedSourceMethod(methodCallExpr) match
        case Some(declaration) if declaration.isStatic || declaration.isPrivate || declaration.isFinal =>
          declarationSignature(declaration) match
            case Some(signature) =>
              passthroughParameterIndex(signature, declaration) match
                case Some(parameterIndex) if methodCallExpr.getArguments.size() > parameterIndex =>
                  provenanceOf(methodCallExpr.getArgument(parameterIndex))
                case _ => NullProvenance.NotProven
            case None => NullProvenance.NotProven
        case _ => NullProvenance.NotProven

    private def resolvedSourceMethod(methodCallExpr: MethodCallExpr): Option[MethodDeclaration] =
      Try(methodCallExpr.resolve()).toOption.collect {
        case javaParserMethod: JavaParserMethodDeclaration => javaParserMethod.getWrappedNode
      }

    // simple passthrough summary: a source method whose whole body is exactly `return <parameter>;`
    private def passthroughParameterIndex(signature: String, declaration: MethodDeclaration): Option[Int] =
      passthroughCache.getOrElseUpdate(
        signature,
        declaration.getBody.toScala.flatMap { body =>
          val statements = body.getStatements.asScala.toSeq
          Option.when(statements.sizeIs == 1) {
            statements.head match
              case returnStmt: ReturnStmt =>
                returnStmt.getExpression.toScala.flatMap {
                  case returnedName: NameExpr =>
                    declaration.getParameters.asScala.zipWithIndex
                      .collectFirst { case (parameter, index) if parameter.getNameAsString == returnedName.getNameAsString => index }
                  case _ => None
                }
              case _ => None
          }.flatten
        }
      )

    def parameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
      Option(parameterCache.get(method)).flatMap(_.get(parameterIndex)) match
        case Some(cached) => cached
        case None =>
          val inProgress = Option(inProgressParameters.get(method)).getOrElse {
            val created = mutable.Set.empty[Int]
            inProgressParameters.put(method, created)
            created
          }
          if parameterIndex >= method.getParameters.size() || inProgress.contains(parameterIndex) then
            NullProvenance.NotProven
          else
            inProgress.add(parameterIndex)
            val computed = computeParameterProvenance(method, parameterIndex)
            inProgress.remove(parameterIndex)
            val results = Option(parameterCache.get(method)).getOrElse {
              val created = mutable.Map.empty[Int, NullProvenance]
              parameterCache.put(method, created)
              created
            }
            results.update(parameterIndex, computed)
            computed

    private def computeParameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
      val modifiers = method.getModifiers.asScala.toSeq.map(_.getKeyword)
      val isStatic = modifiers.contains(Modifier.Keyword.STATIC)
      val isPrivate = modifiers.contains(Modifier.Keyword.PRIVATE)
      // Public/protected entrypoints remain open until external caller closure is established.
      if method.isPublic || method.isProtected || (!isStatic && !isPrivate) then return NullProvenance.NotProven

      declarationSignature(method) match
        case None => NullProvenance.NotProven
        case Some(signature) =>
          if isPrivate then closedTypeCallerProvenance(method, signature, parameterIndex)
          else closureCallerProvenance(method, signature, parameterIndex)

    private def declarationSignature(method: MethodDeclaration): Option[String] =
      Try(method.resolve().getQualifiedSignature).toOption

    private def resolvedCallSignature(call: MethodCallExpr): Either[Unit, Option[String]] =
      Try(call.resolve().getQualifiedSignature).toEither.left.map(_ => ()).map(Some(_))

  // private helper: the enclosing top-level type is the complete caller scope
    private def closedTypeCallerProvenance(method: MethodDeclaration, signature: String, parameterIndex: Int): NullProvenance =
      outermostEnclosingType(method) match
        case None => NullProvenance.NotProven
        case Some(scope) =>
          val calls = scope.findAll(classOf[MethodCallExpr]).asScala.toSeq.filter(_.getNameAsString == method.getNameAsString)
          val methodRefs = scope.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.filter(_.getIdentifier == method.getNameAsString)
          if methodRefs.nonEmpty then NullProvenance.NotProven
          else callerJoin(calls, signature, parameterIndex)

    // static non-private helper: callers may live in this module and in any module that transitively depends on it
    private def closureCallerProvenance(method: MethodDeclaration, signature: String, parameterIndex: Int): NullProvenance =
      val packageName = method.findCompilationUnit().toScala
        .flatMap(_.getPackageDeclaration.toScala).map(_.getNameAsString).getOrElse("")
      val evidence = candidateFilesByName(method.getNameAsString).map { path =>
        parsedUnit(path) match
          case None => NullProvenance.NotProven
          case Some(unit) if unit.getPackageDeclaration.toScala.map(_.getNameAsString).getOrElse("") == packageName =>
            candidateFileProvenance(path, method.getNameAsString, signature, parameterIndex)
          case Some(_) => NullProvenance.ProvenNonNull(Vector.empty)
      }
      NullProvenance.joinAll(evidence) match
        case proven: NullProvenance.ProvenNonNull if proven.originLabels.nonEmpty => proven
        case _ => NullProvenance.NotProven

    private def candidateFileProvenance(path: Path, methodName: String, signature: String, parameterIndex: Int): NullProvenance =
      parsedUnit(path) match
        case None => NullProvenance.NotProven // unparseable candidate file: fail open
        case Some(cu) =>
          val rawText = fileTexts.getOrElseUpdate(path, Try(Files.readString(path)).toOption.getOrElse(""))
          val stripped = PlacementRepoIndex.stripCommentsAndLiterals(rawText)
          val namePattern = s"\\b$methodName\\b".r
          // a name that survives only inside string literals hints at reflective access: fail open
          if namePattern.findFirstIn(stripped).isEmpty && namePattern.findFirstIn(rawText).isDefined then
            NullProvenance.NotProven
          else
            val calls = cu.findAll(classOf[MethodCallExpr]).asScala.toSeq.filter(_.getNameAsString == methodName)
            val methodRefs = cu.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.filter(_.getIdentifier == methodName)
            if methodRefs.nonEmpty then NullProvenance.NotProven
            else callerJoin(calls, signature, parameterIndex)

    private def callerJoin(
      calls: Seq[MethodCallExpr],
      signature: String,
      parameterIndex: Int
    ): NullProvenance =
      val callerEdges = calls.map { call =>
        resolvedCallSignature(call) match
          case Right(Some(resolvedSignature)) if resolvedSignature == signature =>
            Option.when(call.getArguments.size() > parameterIndex)(provenanceOf(call.getArgument(parameterIndex)))
              .getOrElse(NullProvenance.NotProven)
          case Right(_) => NullProvenance.ProvenNonNull(Vector.empty) // verified call to a different method: not a caller
          case Left(_)  => NullProvenance.NotProven // unresolvable same-name call: potential open caller
      }
      if callerEdges.isEmpty then
        NullProvenance.NotProven
      else
        NullProvenance.joinAll(callerEdges) match
          case proven: NullProvenance.ProvenNonNull if proven.originLabels.nonEmpty => proven
          case _ => NullProvenance.NotProven

    private def outermostEnclosingType(node: Node): Option[TypeDeclaration[?]] =
      val ancestors = Iterator
        .iterate(node.getParentNode.toScala)(_.flatMap(_.getParentNode.toScala))
        .takeWhile(_.nonEmpty)
        .flatten
        .toList
      ancestors.collect { case typeDecl: TypeDeclaration[?] => typeDecl }.lastOption

    private def parsedUnit(path: Path): Option[CompilationUnit] =
      parsedUnits.getOrElseUpdate(
        path,
        Try(env.parser.parse(path)).toOption.flatMap(parseResult =>
          Option.when(parseResult.isSuccessful && parseResult.getResult.isPresent)(parseResult.getResult.get)
        )
      )

    private def candidateFilesByName(methodName: String): Seq[Path] =
      candidateFilesCache.getOrElseUpdate(
        methodName,
        productionCallerFiles.flatMap { path =>
          val text = fileTexts.getOrElseUpdate(path, Try(Files.readString(path)).toOption.getOrElse(""))
          Option.when(text.isEmpty || s"\\b$methodName\\b".r.findFirstIn(text).isDefined)(path)
        }
      )

    private def productionCallerFiles: Seq[Path] =
      productionCallerFilesCache.getOrElse {
        val files =
          if env.module.path == adHocModuleName then PlacementRepoIndex.walkJavaFiles(root.resolve("tools/fixtures/java-lint"))
          else
            val dependents = metadata.modules.values.filter { module =>
              metadata.transitiveProjectDependencies(module.path).exists(_.path == env.module.path)
            }
            (env.module +: dependents.toSeq).distinct.flatMap(module => PlacementRepoIndex.walkJavaFiles(module.directory))
        val production = files.filter { path =>
          val normalized = path.toString.replace('\\', '/')
          (normalized.contains("/src/main/java/") || normalized.contains("/src/dev/java/") ||
            (env.module.path == adHocModuleName && normalized.contains("/tools/fixtures/java-lint/"))) &&
            !normalized.contains("/src/test/java/")
        }
        productionCallerFilesCache = Some(production)
        production
      }


  private lazy val rules: Seq[JavaLintRule] = Seq(
    deterministicSchemaStyleRule,
    noSystemOutRule,
    thinServiceRelayRule,
    noNarrativeClassJavadocRule,
    closedSetStringStateRule,
    trivialConverterWrapperRule,
    publicOrDomainNullReturnRule,
    dtoApiFieldNoRawArrayRule,
    noDtoRecordContractRule,
    dtoRequestResponsePublicFieldsOnlyRule,
    dtoNoInlineDefaultForOptionalObjectRule,
    boBoundaryDtoSeparationRule,
    webserviceExactlyOneHttpMethodRule,
    webserviceMethodRequiresPathRule,
    webservicePathParamMatchRule,
    webserviceSingleRequestBeanRule,
    webserviceQueryParamBeanShapeRule,
    dtoFieldRequiresPropertyOrQueryParamRule,
    dtoEnumValueRequiresPropertyRule,
    dtoNoDuplicatePropertyNameRule,
    dbPrimaryKeyNoNotNullRule,
    cacheLoaderNoNullRule,
    noMethodLevelRequestDefaultRule,
    noPathParamBlankGuardRule,
    noSingleDocWriteInLoopRule,
    singleDocWriteInLoopCandidateRule,
    annotationOwnedValidationRule,
    annotationContractViolatingAssignmentRule,
    fullyQualifiedNamesRule,
    containerTypePostfixNamingRule,
    dtoPluralListOperationDriftRule,
    transactionCommitRequiredRule,
    sqlNoWildcardSelectRule,
    sqlNoSingleQuoteSqlRule,
    sqlPreferRepositoryPartialUpdateRule,
    sqlPreferDbStringUtilPlaceholderTextRule,
    sqlPreferDbStringUtilTableNameRule,
    preferEnumConverterNullableSameNameRule,
    noRedundantEnumConverterNullCheckRule,
    noEnumConverterNullableForNotNullRule,
    preferSameNameEnumConversionRule,
    noRedundantNullabilityOnProvenNotNullRule,
    preferNullUtilsNullLiftRule,
    preferCollectionUtilNullEmptyCheckRule,
    preferCollectionUtilSafeListRule,
    adjacentStreamMapRule,
    adjacentStreamFilterRule,
    multiStageStreamMapFilterRule,
    collectorsToListRule,
    dtoForbidCrossDtoNestedTypeRule,
    topLevelTypeTwoConsumersRule,
    duplicateNestedTypeAcrossFilesRule,
    noRawJdkConcurrencyRule,
    loggerFieldShapeRule,
    managedOwnerNoStaticMethodRule,
    serviceOwnerNamingGrammarRule,
    privateHelperLocalityRule,
    orphanPrivateHelperRule,
    serviceCapabilityCohesionRule,
    preferCorengCollectionConstructorsRule,
    preferStringsFormatRule
  )

  def invoke(args: Array[String]): JavaLintResult =
    parseOptions(args) match
      case Left(message) =>
        val lines = usageLines(message)
        if message == ScanCliOptions.helpRequestedMessage then JavaLintResult.Help(lines)
        else JavaLintResult.Usage(lines)
      case Right(options) =>
        scan(options).unsafeRunSync() match
          case Left(incomplete) => JavaLintResult.Incomplete(incomplete)
          case Right(report)    => JavaLintResult.Completed(report)

  private def usageLines(message: String): List[String] =
    List(
      message,
      "",
      "JavaLint -- module-aware local semantic Java lint",
      "",
      "Usage:",
      "  ./tools/java-lint.sc [--module <gradle-module>] [--rules <rule1,rule2>] <File.java> [<File2.java> ...]",
      "",
      "Available rules:"
    ) ++ rules.map(rule => s"  - ${rule.id.padTo(42, ' ')}${rule.description}").toList

  private def scan(options: ScanCliOptions): IO[Either[List[String], ScanReport]] =
    for
      root <- IO(Paths.get("").toAbsolutePath.normalize)
      metadata <- IO.blocking(RepoMetadata.load(root))
      prepared <- prepareScan(options, root, metadata)
      result <-
        if prepared.incompleteSemanticExecution.nonEmpty then
          IO.pure(Left(prepared.incompleteSemanticExecution))
        else
          for
            syntaxResults <- runSyntaxPhase(prepared.syntaxFileScans, prepared.syntaxMaxWorkers)
            semanticResults <- runSemanticPhase(prepared.semanticModuleScans, prepared.semanticMaxWorkers, root, metadata)
          yield
            val findings = (syntaxResults.flatMap(_.findings) ++ semanticResults.flatMap(_.findings))
              .sortBy(finding => (finding.file, finding.line, finding.rule))
            val errors = prepared.errors ++ syntaxResults.flatMap(_.errors) ++ semanticResults.flatMap(_.errors)
            Right(ScanReport(findings, errors))
    yield result

  private def prepareScan(
    options: ScanCliOptions,
    root: Path,
    metadata: RepoMetadata
  ): IO[PreparedScan] =
    IO.blocking {
      val selectedRules = rules.filter(rule => RuleFilter.accepts(rule.id, rule.aliases, options.normalizedRuleFilter))
      val syntaxRules = selectedRules.filter(_.phase == JavaLintPhase.SyntaxOnly)
      val semanticRules = selectedRules.filter(_.phase == JavaLintPhase.Semantic)

      val errors = mutable.ListBuffer.empty[String]
      val contexts = options.filePaths.flatMap { rawFilePath =>
        val absolutePath = toAbsolutePath(root, rawFilePath)
        if !Files.exists(absolutePath) then
          errors += s"File not found: $rawFilePath"
          None
        else
          resolveModule(metadata, absolutePath, options.moduleOverride, root) match
            case Left(error) =>
              errors += error
              None
            case Right(module) =>
              Some(JavaLintContext(root, displayPath(root, absolutePath, rawFilePath), absolutePath, module))
      }.sortBy(_.displayPath)

      val syntaxFileScans = contexts.flatMap(context => prepareFileScan(context, syntaxRules))
      val semanticFileScans = contexts.flatMap(context => prepareFileScan(context, semanticRules))

      val incompleteSemanticExecution = mutable.ListBuffer.empty[String]
      val semanticModuleScans = semanticFileScans
        .groupBy(_.context.module.path)
        .toSeq
        .sortBy(_._1)
        .flatMap { case (_, fileScans) =>
          val module = fileScans.head.context.module
          val classpathResult =
            if module.path == adHocModuleName then Right(Nil)
            else ExternalClasspathResolver.resolve(metadata.transitiveExternalDependencies(module.path))
          classpathResult match
            case Left(diagnostic) =>
              incompleteSemanticExecution += s"incomplete semantic execution for module ${module.path}: $diagnostic"
              None
            case Right(externalClasspath) =>
              Some(
                SemanticModuleScan(
                  module = module,
                  fileScans = fileScans.sortBy(_.context.displayPath),
                  sourceRoots = moduleSourceRoots(metadata, module),
                  externalClasspath = externalClasspath
                )
              )
        }

      val availableProcessors = math.max(1, Runtime.getRuntime.availableProcessors())
      PreparedScan(
        errors = errors.toList,
        syntaxFileScans = syntaxFileScans,
        semanticModuleScans = semanticModuleScans,
        syntaxMaxWorkers = math.min(availableProcessors, math.max(1, syntaxFileScans.size)),
        semanticMaxWorkers = math.min(availableProcessors, math.max(1, semanticModuleScans.size)),
        incompleteSemanticExecution = incompleteSemanticExecution.toList
      )
    }

  private def prepareFileScan(
    context: JavaLintContext,
    candidateRules: Seq[JavaLintRule]
  ): Option[PreparedFileScan] =
    val applicableRules = candidateRules.filter(_.applicable(context))
    Option.when(applicableRules.nonEmpty) {
      PreparedFileScan(
        context = context,
        rules = applicableRules,
        needs = applicableRules.flatMap(_.needs).toSet
      )
    }

  private def runSyntaxPhase(
    syntaxFileScans: Seq[PreparedFileScan],
    maxWorkers: Int
  ): IO[Seq[FileScanResult]] =
    parallelTraverseBounded(syntaxFileScans, maxWorkers)(scanSyntaxFile)

  private def runSemanticPhase(
    semanticModuleScans: Seq[SemanticModuleScan],
    maxWorkers: Int,
    root: Path,
    metadata: RepoMetadata
  ): IO[Seq[FileScanResult]] =
    parallelTraverseBounded(semanticModuleScans, maxWorkers)(scanSemanticModule(root, metadata, _))

  private def parallelTraverseBounded[A, B](
    inputs: Seq[A],
    maxWorkers: Int
  )(task: A => IO[B]): IO[Seq[B]] =
    if inputs.isEmpty then IO.pure(Nil)
    else
      Semaphore[IO](math.max(1, maxWorkers).toLong).flatMap { semaphore =>
        inputs.parTraverse(input => semaphore.permit.use(_ => task(input)))
      }

  private def scanSyntaxFile(fileScan: PreparedFileScan): IO[FileScanResult] =
    for
      parser <- IO.blocking(buildSyntaxParser())
      parsed <- IO.blocking(parseCompilationUnit(parser, fileScan.context))
    yield
      parsed match
        case Left(error) =>
          FileScanResult(Nil, Seq(error))
        case Right(compilationUnit) =>
          val fileIndex = buildFileIndex(compilationUnit, fileScan.needs)
          FileScanResult(scanRules(fileScan.context, fileScan.rules, fileIndex, None), Nil)

  private def scanSemanticModule(root: Path, metadata: RepoMetadata, moduleScan: SemanticModuleScan): IO[FileScanResult] =
    for
      env <- IO.blocking(buildSemanticEnv(moduleScan))
      provenanceEngine = new NonNullProvenanceEngine(env, root, metadata)
      fileResults <- moduleScan.fileScans.toList.traverse(scanSemanticFile(env, provenanceEngine, _))
    yield fileResults.foldLeft(FileScanResult.empty)(_.combine(_))

  private def scanSemanticFile(
    env: ModuleSemanticEnv,
    provenanceEngine: NonNullProvenanceEngine,
    fileScan: PreparedFileScan
  ): IO[FileScanResult] =
    IO.blocking(parseCompilationUnit(env.parser, fileScan.context)).map {
      case Left(error) =>
        FileScanResult(Nil, Seq(error))
      case Right(compilationUnit) =>
        val fileIndex = buildFileIndex(compilationUnit, fileScan.needs)
        val semanticMemo = new JavaLintSemanticMemo(fileIndex, provenanceEngine)
        FileScanResult(scanRules(fileScan.context, fileScan.rules, fileIndex, Some(semanticMemo)), Nil)
    }

  private def scanRules(
    context: JavaLintContext,
    rules: Seq[JavaLintRule],
    fileIndex: JavaLintFileIndex,
    semanticMemoOpt: Option[JavaLintSemanticMemo]
  ): Seq[LintFinding] =
    rules.flatMap(rule => rule.scan(context, fileIndex, semanticMemoOpt))

  private def parseOptions(args: Array[String]): Either[String, ScanCliOptions] =
    Try(ScanCliOptions.parse(args)).toEither.left.map(_.getMessage)

  private def resolveModule(
    metadata: RepoMetadata,
    absolutePath: Path,
    moduleOverride: Option[String],
    root: Path
  ): Either[String, RepoModule] =
    moduleOverride match
      case Some(modulePath) =>
        metadata.module(modulePath).toRight(s"Unknown Gradle module override: $modulePath")
      case None =>
        Right(metadata.inferModule(absolutePath).getOrElse(adHocModule(root)))

  private def buildSyntaxParser(): JavaParser =
    val configuration = new ParserConfiguration()
    configuration.setLanguageLevel(ParserConfiguration.LanguageLevel.BLEEDING_EDGE)
    new JavaParser(configuration)

  private def parseCompilationUnit(
    parser: JavaParser,
    context: JavaLintContext
  ): Either[String, CompilationUnit] =
    val parseResult = parser.parse(context.absolutePath)
    if parseResult.isSuccessful && parseResult.getResult.isPresent then
      Right(parseResult.getResult.get)
    else
      Left(
        s"Unable to parse ${context.displayPath}: ${parseResult.getProblems.asScala.map(_.getVerboseMessage).mkString("; ")}"
      )

  private def buildSemanticEnv(moduleScan: SemanticModuleScan): ModuleSemanticEnv =
    val typeSolver = new CombinedTypeSolver()
    typeSolver.add(new ReflectionTypeSolver())

    moduleScan.sourceRoots.foreach { sourceRoot =>
      Try(typeSolver.add(new JavaParserTypeSolver(sourceRoot.toFile)))
    }

    moduleScan.externalClasspath.foreach { jarPath =>
      Try(typeSolver.add(new JarTypeSolver(jarPath))).failed.foreach(_ => ())
    }

    val configuration = new ParserConfiguration()
    configuration.setLanguageLevel(ParserConfiguration.LanguageLevel.BLEEDING_EDGE)
    configuration.setSymbolResolver(new JavaSymbolSolver(typeSolver))

    ModuleSemanticEnv(moduleScan.module, new JavaParser(configuration), typeSolver)

  private def buildFileIndex(
    compilationUnit: CompilationUnit,
    needs: Set[JavaLintAstNeed]
  ): JavaLintFileIndex =
    JavaLintFileIndex(
      compilationUnit = compilationUnit,
      methodCalls =
        if needs.contains(JavaLintAstNeed.MethodCalls) then compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq
        else Nil,
      methodDeclarations =
        if needs.contains(JavaLintAstNeed.MethodDeclarations) then compilationUnit.findAll(classOf[MethodDeclaration]).asScala.toSeq
        else Nil,
      fieldDeclarations =
        if needs.contains(JavaLintAstNeed.FieldDeclarations) then compilationUnit.findAll(classOf[FieldDeclaration]).asScala.toSeq
        else Nil,
      returnStatements =
        if needs.contains(JavaLintAstNeed.ReturnStatements) then compilationUnit.findAll(classOf[ReturnStmt]).asScala.toSeq
        else Nil,
      assignmentExpressions =
        if needs.contains(JavaLintAstNeed.Assignments) then compilationUnit.findAll(classOf[AssignExpr]).asScala.toSeq
        else Nil,
      packageName = currentPackageName(compilationUnit)
    )

  private def moduleSourceRoots(
    metadata: RepoMetadata,
    module: RepoModule
  ): Seq[Path] =
    if module.path == adHocModuleName then Nil
    else metadata.transitiveSourceRoots(module.path).filter(Files.exists(_))

  private def adHocModule(root: Path): RepoModule =
    RepoModule(adHocModuleName, root, Nil, Set.empty, Set.empty)

  private def toAbsolutePath(root: Path, rawFilePath: String): Path =
    val path = Paths.get(rawFilePath)
    if path.isAbsolute then path.normalize else root.resolve(path).normalize

  private def displayPath(root: Path, absolutePath: Path, rawFilePath: String): String =
    Try(root.relativize(absolutePath).toString)
      .toOption
      .filter(_.nonEmpty)
      .getOrElse(rawFilePath)

  private def lineOf(node: Node): Int =
    node.getRange.map(_.begin.line).orElse(-1)

  private def methodBody(method: MethodDeclaration): Option[BlockStmt] =
    method.getBody.toScala

  private def singleMethodCall(statement: Statement): Option[MethodCallExpr] =
    statement match
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala.collect { case call: MethodCallExpr => call }
      case expressionStmt: ExpressionStmt =>
        expressionStmt.getExpression match
          case call: MethodCallExpr => Some(call)
          case _ => None
      case _ =>
        None

  private def directReceiverName(expression: Expression): Option[String] =
    expression match
      case nameExpr: NameExpr =>
        Some(nameExpr.getNameAsString)
      case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
        Some(fieldAccessExpr.getNameAsString)
      case _ =>
        None

  private def directReceiverName(call: MethodCallExpr): Option[String] =
    call.getScope.toScala.flatMap(directReceiverName)

  private def sameExpression(left: Expression, right: Expression): Boolean =
    unwrapExpression(left).toString == unwrapExpression(right).toString

  private def isNullLiteral(expression: Expression): Boolean =
    unwrapExpression(expression).isInstanceOf[NullLiteralExpr]

  private def isListOfCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "of" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toScala.exists(_.toString == "List")
      case _ =>
        false

  private def isSetOfCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "of" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toScala.exists(_.toString == "Set")
      case _ =>
        false

  private def isCollectionsEmptyFactoryCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        Set("emptyList", "emptySet").contains(methodCallExpr.getNameAsString) &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toScala.exists(_.toString == "Collections")
      case _ =>
        false

  private def isEmptyCollectionFactoryCall(expression: Expression): Boolean =
    isListOfCall(expression) || isSetOfCall(expression) || isCollectionsEmptyFactoryCall(expression)

  private def isWhitespaceOnlyStringLiteral(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case literalStringValueExpr: LiteralStringValueExpr =>
        literalStringValueExpr.getValue.trim.isEmpty
      case _ =>
        false

  private def isInsideConstructor(assignExpr: AssignExpr): Boolean =
    assignExpr.findAncestor(classOf[ConstructorDeclaration]).isPresent

  private def nullComparedExpression(
    expression: Expression,
    operator: BinaryExpr.Operator
  ): Option[Expression] =
    unwrapExpression(expression) match
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == operator =>
        if isNullLiteral(binaryExpr.getLeft) then Some(binaryExpr.getRight)
        else if isNullLiteral(binaryExpr.getRight) then Some(binaryExpr.getLeft)
        else None
      case _ =>
        None

  private def nullableConditionalBranches(conditionalExpr: ConditionalExpr): Option[(Expression, Expression)] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Option.when(isNullLiteral(conditionalExpr.getThenExpr) && !isNullLiteral(conditionalExpr.getElseExpr)) {
          checkedExpression -> conditionalExpr.getElseExpr
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Option.when(isNullLiteral(conditionalExpr.getElseExpr) && !isNullLiteral(conditionalExpr.getThenExpr)) {
              checkedExpression -> conditionalExpr.getThenExpr
            }
          )
      )

  private def collectionNullEmptyBranches(binaryExpr: BinaryExpr): Option[(Expression, String)] =
    Option.when(isStandaloneLogicalExpression(binaryExpr)) {
      binaryExpr.getOperator match
        case BinaryExpr.Operator.OR =>
          for
            checkedExpression <- nullComparedExpression(binaryExpr.getLeft, BinaryExpr.Operator.EQUALS)
            emptyReceiver <- emptyReceiver(binaryExpr.getRight, negated = false)
            if sameExpression(checkedExpression, emptyReceiver)
          yield checkedExpression -> "CollectionUtil.isEmpty"
        case BinaryExpr.Operator.AND =>
          for
            checkedExpression <- nullComparedExpression(binaryExpr.getLeft, BinaryExpr.Operator.NOT_EQUALS)
            emptyReceiver <- emptyReceiver(binaryExpr.getRight, negated = true)
            if sameExpression(checkedExpression, emptyReceiver)
          yield checkedExpression -> "CollectionUtil.notNullAndEmpty"
        case _ =>
          None
    }.flatten

  private def emptyReceiver(expression: Expression, negated: Boolean): Option[Expression] =
    val candidateExpression =
      if negated then
        unwrapExpression(expression) match
          case unaryExpr: UnaryExpr if unaryExpr.getOperator == UnaryExpr.Operator.LOGICAL_COMPLEMENT =>
            Some(unaryExpr.getExpression)
          case _ =>
            None
      else Some(expression)

    candidateExpression.flatMap { candidate =>
      unwrapExpression(candidate) match
        case methodCallExpr: MethodCallExpr
            if methodCallExpr.getNameAsString == "isEmpty" &&
               methodCallExpr.getArguments.isEmpty &&
               methodCallExpr.getScope.isPresent =>
          Some(methodCallExpr.getScope.get)
        case _ =>
          None
    }

  private def isStandaloneLogicalExpression(expression: Expression): Boolean =
    expression.getParentNode.toScala match
      case Some(_: EnclosedExpr) =>
        expression.getParentNode.toScala.flatMap(_.getParentNode.toScala) match
          case Some(parentBinaryExpr: BinaryExpr)
              if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
            false
          case _ =>
            true
      case Some(parentBinaryExpr: BinaryExpr)
          if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
        false
      case _ =>
        true

  private def isNameCallOnExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "name" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toScala.exists(scope => sameExpression(scope, checkedExpression))
      case _ =>
        false

  private def enumValueOfCall(expression: Expression, checkedExpression: Expression): Option[String] =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "valueOf" &&
             methodCallExpr.getArguments.size() == 1 &&
             methodCallExpr.getScope.isPresent &&
             isNameCallOnExpression(methodCallExpr.getArgument(0), checkedExpression) =>
        Some(methodCallExpr.getScope.get.toString)
      case _ =>
        None

  private def singleLambdaParameterName(lambdaExpr: LambdaExpr): Option[String] =
    Option.when(lambdaExpr.getParameters.size() == 1)(lambdaExpr.getParameter(0).getNameAsString)

  private def isParameterReference(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case nameExpr: NameExpr => nameExpr.getNameAsString == parameterName
      case _ => false

  private def fieldAccessOnParameter(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        fieldAccessExpr.getScope match
          case scopeNameExpr: NameExpr => scopeNameExpr.getNameAsString == parameterName
          case _ => false
      case _ =>
        false

  private def helperCallOnExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr => methodCallExpr.getArguments.size() == 1 && sameExpression(methodCallExpr.getArgument(0), checkedExpression)
      case _ => false

  private def nullLiftLambda(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr =>
        singleLambdaParameterName(lambdaExpr).exists(parameterName =>
          lambdaBodyExpression(lambdaExpr).exists(body =>
            fieldAccessOnParameter(body, parameterName) ||
            helperCallOnParameter(body, parameterName)
          )
        )
      case methodReferenceExpr: MethodReferenceExpr =>
        methodReferenceExpr.getIdentifier.nonEmpty
      case _ =>
        false

  private def helperCallOnParameter(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getArguments.size() == 1 && isParameterReference(methodCallExpr.getArgument(0), parameterName)
      case _ =>
        false

  private def optionalChainSource(methodCallExpr: MethodCallExpr): Option[Expression] =
    val chain = methodCallScopeChain(methodCallExpr)
    val ofNullableCalls = chain.filter(_.getNameAsString == "ofNullable")
    Option.when(ofNullableCalls.size == 1 && ofNullableCalls.head.getArguments.size() == 1)(ofNullableCalls.head.getArgument(0))

  private def exactOptionalChain(methodCallExpr: MethodCallExpr, expectedMethodNames: Set[String]): Boolean =
    methodCallScopeChain(methodCallExpr).map(_.getNameAsString).toSet == expectedMethodNames

  private def optionalSingleMapArgument(methodCallExpr: MethodCallExpr): Option[Expression] =
    val chain = methodCallScopeChain(methodCallExpr)
    val mapCalls = chain.filter(_.getNameAsString == "map")
    Option.when(mapCalls.size == 1 && mapCalls.head.getArguments.size() == 1)(mapCalls.head.getArgument(0))

  private def nullUtilsOptionalMatch(methodCallExpr: MethodCallExpr): Option[NullLiftMatch] =
    Option.when(
      methodCallExpr.getNameAsString == "orElse" &&
      methodCallExpr.getArguments.size() == 1 &&
      isNullLiteral(methodCallExpr.getArgument(0)) &&
      exactOptionalChain(methodCallExpr, Set("orElse", "map", "ofNullable"))
    )(methodCallExpr).flatMap { orElseCall =>
      for
        sourceExpression <- optionalChainSource(orElseCall)
        mapArgument <- optionalSingleMapArgument(orElseCall)
        if nullLiftLambda(mapArgument)
      yield NullLiftMatch(orElseCall, sourceExpression)
    }

  private def enumConverterOptionalMatch(methodCallExpr: MethodCallExpr): Option[EnumConverterMatch] =
    Option.when(
      methodCallExpr.getNameAsString == "orElse" &&
      methodCallExpr.getArguments.size() == 1 &&
      isNullLiteral(methodCallExpr.getArgument(0)) &&
      exactOptionalChain(methodCallExpr, Set("orElse", "map", "ofNullable"))
    )(methodCallExpr).flatMap { orElseCall =>
      for
        sourceExpression <- optionalChainSource(orElseCall)
        mapArgument <- optionalSingleMapArgument(orElseCall)
        lambdaExpr <- unwrapExpression(mapArgument) match
          case lambdaExpr: LambdaExpr => Some(lambdaExpr)
          case _ => None
        parameterName <- singleLambdaParameterName(lambdaExpr)
        lambdaBody <- lambdaBodyExpression(lambdaExpr)
        targetEnumOwner <- enumValueOfCall(lambdaBody, new NameExpr(parameterName))
      yield EnumConverterMatch(orElseCall, sourceExpression, targetEnumOwner)
    }

  private def safeListOptionalMatch(methodCallExpr: MethodCallExpr): Option[SafeListMatch] =
    Option.when(
      methodCallExpr.getNameAsString == "orElse" &&
      methodCallExpr.getArguments.size() == 1 &&
      isListOfCall(methodCallExpr.getArgument(0)) &&
      exactOptionalChain(methodCallExpr, Set("orElse", "ofNullable"))
    )(methodCallExpr).flatMap { orElseCall =>
      optionalChainSource(orElseCall).map(sourceExpression => SafeListMatch(orElseCall, sourceExpression))
    }

  private def enumConverterConditionalMatch(conditionalExpr: ConditionalExpr): Option[EnumConverterMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nullBranch, nonNullBranch) =>
      enumValueOfCallInExpression(nonNullBranch, checkedExpression).map(targetEnumOwner =>
        EnumConverterMatch(conditionalExpr, checkedExpression, targetEnumOwner, Option.unless(isNullLiteral(nullBranch))(nullBranch))
      )
    }

  private def nullGuardedConditionalBranches(conditionalExpr: ConditionalExpr): Option[(Expression, Expression, Expression)] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .map(checkedExpression => (checkedExpression, conditionalExpr.getThenExpr, conditionalExpr.getElseExpr))
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .map(checkedExpression => (checkedExpression, conditionalExpr.getElseExpr, conditionalExpr.getThenExpr))
      )

  private def enumValueOfCallInExpression(expression: Expression, checkedExpression: Expression): Option[String] =
    unwrapExpression(expression).findAll(classOf[MethodCallExpr]).asScala.toSeq
      .flatMap(methodCallExpr => enumValueOfCall(methodCallExpr, checkedExpression))
      .headOption

  private def enumValueOfCallInStatement(statement: Statement, checkedExpression: Expression): Option[String] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumValueOfCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala.flatMap(enumValueOfCallInExpression(_, checkedExpression))
      case _ =>
        None

  private def enumConverterValueOfNullableSource(methodCallExpr: MethodCallExpr): Option[(Expression, String)] =
    Option.when(
      methodCallExpr.getNameAsString == "valueOfNullable" &&
      methodCallExpr.getArguments.size() >= 2 &&
      methodCallExpr.getScope.toScala.exists(scope => scope.toString == "EnumConverter" || scope.toString.endsWith(".EnumConverter"))
    ) {
      methodCallExpr.getArgument(0) -> methodCallExpr.getArgument(1).toString.stripSuffix(".class")
    }

  private def enumConverterValueOfNullableCallInExpression(
    expression: Expression,
    checkedExpression: Expression
  ): Option[(MethodCallExpr, String)] =
    unwrapExpression(expression).findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { methodCallExpr =>
      enumConverterValueOfNullableSource(methodCallExpr).flatMap { case (sourceExpression, targetEnumOwner) =>
        Option.when(sameExpression(sourceExpression, checkedExpression))(methodCallExpr -> targetEnumOwner)
      }
    }.headOption

  private def enumConverterValueOfNullableCallInStatement(
    statement: Statement,
    checkedExpression: Expression
  ): Option[(MethodCallExpr, String)] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumConverterValueOfNullableCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala.flatMap(enumConverterValueOfNullableCallInExpression(_, checkedExpression))
      case _ =>
        None

  private def singleThenStatement(ifStmt: IfStmt): Option[Statement] =
    ifStmt.getThenStmt match
      case blockStmt: BlockStmt =>
        Option.when(blockStmt.getStatements.size() == 1)(blockStmt.getStatement(0))
      case statement =>
        Some(statement)

  private def redundantEnumConverterNullGuardMatch(ifStmt: IfStmt): Option[RedundantEnumConverterNullGuardMatch] =
    Option.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement <- singleThenStatement(guardedIfStmt)
        _ <- enumConverterValueOfNullableCallInStatement(statement, checkedExpression)
      yield RedundantEnumConverterNullGuardMatch(guardedIfStmt, checkedExpression)
    }

  private def redundantEnumConverterNullGuardMatch(conditionalExpr: ConditionalExpr): Option[RedundantEnumConverterNullGuardMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, _, nonNullBranch) =>
      enumConverterValueOfNullableCallInExpression(nonNullBranch, checkedExpression).map(_ =>
        RedundantEnumConverterNullGuardMatch(conditionalExpr, checkedExpression)
      )
    }

  private def enumConverterIfGuardMatch(ifStmt: IfStmt): Option[EnumConverterMatch] =
    Option.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement <- singleThenStatement(guardedIfStmt)
        targetEnumOwner <- enumValueOfCallInStatement(statement, checkedExpression)
      yield EnumConverterMatch(guardedIfStmt, checkedExpression, targetEnumOwner)
    }

  private def notNullEnumConverterNullableMatch(
    methodCallExpr: MethodCallExpr,
    memo: JavaLintSemanticMemo
  ): Option[NotNullEnumConverterNullableMatch] =
    for
      (sourceExpression, targetEnumOwner) <- enumConverterValueOfNullableSource(methodCallExpr)
      proven <- provenNonNullOf(memo, sourceExpression)
    yield NotNullEnumConverterNullableMatch(methodCallExpr, sourceExpression, targetEnumOwner, proven.originLabels)

  private def provenNonNullOf(
    memo: JavaLintSemanticMemo,
    expression: Expression
  ): Option[NullProvenance.ProvenNonNull] =
    memo.provenanceOf(expression) match
      case proven: NullProvenance.ProvenNonNull => Some(proven)
      case NullProvenance.NotProven            => None

  private def resolvedEnumDeclaration(expression: Expression): Option[(String, Set[String])] =
    for
      resolvedType <- Try(expression.calculateResolvedType()).toOption
      if resolvedType.isReferenceType
      declaration <- resolvedType.asReferenceType().getTypeDeclaration.toScala
      if declaration.isEnum
    yield (declaration.getQualifiedName, declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet)

  private final case class EnumConstantAccess(
    constantName: String,
    typeName: String,
    typeConstants: Set[String]
  )

  private def enumConstantAccess(expression: Expression): Option[EnumConstantAccess] =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        for
          resolvedConstant <- Try(fieldAccessExpr.resolve()).toOption.collect {
            case enumConstant: ResolvedEnumConstantDeclaration => enumConstant
          }
          resolvedType <- Try(fieldAccessExpr.calculateResolvedType()).toOption
          if resolvedType.isReferenceType
          declaration <- resolvedType.asReferenceType().getTypeDeclaration.toScala
          if declaration.isEnum
        yield EnumConstantAccess(
          constantName = resolvedConstant.getName,
          typeName = declaration.getQualifiedName,
          typeConstants = declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet
        )
      case _ => None

  private def identitySwitchArm(entry: SwitchEntry): Option[(String, Expression)] =
    val labels = entry.getLabels.asScala.toSeq
    for
      _ <- Option.unless(entry.isDefault)(())
      _ <- Option.when(entry.getGuard.isEmpty)(())
      label <- Option.when(labels.sizeIs == 1)(labels.head)
      labelName <- Option(label).collect { case nameExpr: NameExpr => nameExpr.getNameAsString }
      statements = entry.getStatements.asScala.toSeq
      expression <- Option.when(statements.sizeIs == 1) {
        statements.head match
          case expressionStmt: ExpressionStmt => Some(expressionStmt.getExpression)
          case returnStmt: ReturnStmt         => returnStmt.getExpression.toScala
          case _                              => None
      }.flatten
    yield (labelName, expression)

  private final case class SameNameEnumSwitchMatch(
    lineNode: Node,
    selector: Expression,
    sourceTypeName: String,
    targetTypeName: String
  )

  private def sameNameEnumSwitchMatch(
    lineNode: Node,
    selector: Expression,
    entries: Seq[SwitchEntry]
  ): Option[SameNameEnumSwitchMatch] =
    val armOptions = entries.map(identitySwitchArm)
    for
      (sourceTypeName, sourceConstants) <- resolvedEnumDeclaration(selector)
      arms <- Option.when(armOptions.nonEmpty && armOptions.forall(_.isDefined))(armOptions.flatten)
      _ <- Option.when(arms.map(_._1).toSet == sourceConstants && arms.size == sourceConstants.size)(())
      targets = arms.flatMap((_, expression) => enumConstantAccess(expression))
      _ <- Option.when(targets.sizeIs == arms.size)(())
      targetTypes = targets.map(_.typeName).distinct
      targetType <- Option.when(targetTypes.sizeIs == 1)(targetTypes.head)
      // every arm maps case X -> Target.X with identical constant names
      _ <- Option.when(arms.zip(targets).forall { case ((labelName, _), target) => labelName == target.constantName })(())
      targetConstants = targets.head.typeConstants
      // mandatory constant-set equality: genuine translation vocabularies are never flagged
      _ <- Option.when(sourceConstants == targetConstants)(())
    yield SameNameEnumSwitchMatch(lineNode, selector, sourceTypeName, targetType)

  private def nullSensitiveBinaryExpression(binaryExpr: BinaryExpr): Option[Expression] =
    Option.when(Set(BinaryExpr.Operator.EQUALS, BinaryExpr.Operator.NOT_EQUALS).contains(binaryExpr.getOperator)) {
      if isNullLiteral(binaryExpr.getLeft) then Some(binaryExpr.getRight)
      else if isNullLiteral(binaryExpr.getRight) then Some(binaryExpr.getLeft)
      else None
    }.flatten

  private def nullSensitiveCallArgument(methodCallExpr: MethodCallExpr): Option[Expression] =
    val scopeText = methodCallExpr.getScope.toScala.map(_.toString).getOrElse("")
    val argumentCount = methodCallExpr.getArguments.size()
    val name = methodCallExpr.getNameAsString
    val nullSensitive =
      (name == "ofNullable" && scopeText == "Optional" && argumentCount == 1) ||
        (Set("isNull", "nonNull").contains(name) && scopeText == "Objects" && argumentCount == 1) ||
        (name == "requireNonNullElse" && scopeText == "Objects" && argumentCount == 2)
    Option.when(nullSensitive)(methodCallExpr.getArgument(0))

  // if-throw null checks are owned by no-annotation-owned-validation; lambda slices are owned by its validation-lambda scan
  private def ownedByAnnotationOwnedValidation(node: Node): Boolean =
    insideThrowingIfCondition(node) || insideValidationLambda(node)

  private def insideThrowingIfCondition(node: Node): Boolean =
    node.getParentNode.toScala match
      case Some(ifStmt: IfStmt) =>
        containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)
      case Some(parentExpression: Expression) => insideThrowingIfCondition(parentExpression)
      case _                                  => false

  private def insideValidationLambda(node: Node): Boolean =
    node.findAncestor(classOf[LambdaExpr]).toScala.exists { lambdaExpr =>
      lambdaOwningMethodName(lambdaExpr).exists(validationLambdaMethodNames.contains)
    }

  private def nullLiftConditionalMatch(conditionalExpr: ConditionalExpr): Option[NullLiftMatch] =
    nullableConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nonNullBranch) =>
      Option.when(
        fieldAccessOnCheckedExpression(nonNullBranch, checkedExpression) ||
        helperCallOnExpression(nonNullBranch, checkedExpression)
      )(
        NullLiftMatch(conditionalExpr, checkedExpression)
      )
    }

  private def fieldAccessOnCheckedExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr => sameExpression(fieldAccessExpr.getScope, checkedExpression)
      case _ =>
        false

  private def safeListConditionalMatch(conditionalExpr: ConditionalExpr): Option[SafeListMatch] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Option.when(isListOfCall(conditionalExpr.getThenExpr) && sameExpression(conditionalExpr.getElseExpr, checkedExpression)) {
          SafeListMatch(conditionalExpr, checkedExpression)
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Option.when(isListOfCall(conditionalExpr.getElseExpr) && sameExpression(conditionalExpr.getThenExpr, checkedExpression)) {
              SafeListMatch(conditionalExpr, checkedExpression)
            }
          )
      )

  private def resolvedExpressionTypeDescription(expression: Expression): Option[String] =
    Try(expression.calculateResolvedType()).toOption.map(resolvedType =>
      Try(resolvedType.describe()).toOption.getOrElse(resolvedType.toString)
    )

  private def looksLikeCollectionTypeDescription(typeDescription: String): Boolean =
    val rawType = rawTypeName(typeDescription)
    rawType.endsWith("Collection") ||
    rawType.endsWith("List") ||
    rawType.endsWith("Set") ||
    rawType.endsWith("ArrayList") ||
    rawType.endsWith("LinkedList") ||
    rawType.endsWith("HashSet") ||
    rawType.endsWith("LinkedHashSet") ||
    rawType.endsWith("TreeSet")

  private def looksLikeListTypeDescription(typeDescription: String): Boolean =
    val rawType = rawTypeName(typeDescription)
    rawType.endsWith("List") || rawType.endsWith("ArrayList") || rawType.endsWith("LinkedList")

  private def simplePassThroughArguments(method: MethodDeclaration, call: MethodCallExpr): Boolean =
    val parameterNames = method.getParameters.asScala.toList.map(_.getNameAsString)
    val argumentNames = call.getArguments.asScala.toList.map(simpleArgumentName)
    parameterNames == argumentNames

  private def simpleArgumentName(expression: Expression): String =
    expression match
      case nameExpr: NameExpr =>
        nameExpr.getNameAsString
      case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
        s"this.${fieldAccessExpr.getNameAsString}"
      case literal: LiteralStringValueExpr =>
        literal.getValue
      case _ =>
        "<complex>"

  private def enclosingServiceClass(method: MethodDeclaration): Option[ClassOrInterfaceDeclaration] =
    method.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala
      .filter(_.getNameAsString.endsWith("Service"))

  private def outermostEnclosingClass(node: Node): Option[ClassOrInterfaceDeclaration] =
    Iterator
      .iterate(node.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala)(
        _.flatMap(_.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala)
      )
      .takeWhile(_.nonEmpty)
      .flatten
      .toSeq
      .lastOption

  private def currentPackageName(compilationUnit: CompilationUnit): String =
    compilationUnit.getPackageDeclaration.toScala.map(_.getNameAsString).getOrElse("")

  private def isInterfaceDtoPath(displayPath: String): Boolean =
    isApiContractPath(displayPath)

  private def isApiContractPath(displayPath: String): Boolean =
    val normalizedDisplayPath = displayPath.replace('\\', '/')
    normalizedDisplayPath.matches(""".*/(backend|frontend|integration|library)/[^/]*(?:-interface|-api)/src/main/java/.*""") ||
    normalizedDisplayPath.contains("tools/fixtures/java-lint/")

  private def isProductionJavaOrFixturePath(displayPath: String): Boolean =
    val normalizedDisplayPath = displayPath.replace('\\', '/')
    normalizedDisplayPath.contains("/src/main/java/") || normalizedDisplayPath.contains("tools/fixtures/java-lint/")

  private def isProductionJavaNonTestOrFixturePath(displayPath: String): Boolean =
    isProductionJavaOrFixturePath(displayPath) && !displayPath.contains("/src/test/java/")

  private def camelWords(value: String): Seq[String] =
    value.split("(?=[A-Z])").toSeq.filter(_.nonEmpty)

  private def isAllCapsConstant(name: String): Boolean =
    name.nonEmpty &&
    name.exists(_.isUpper) &&
    name.forall(ch => ch.isUpper || ch.isDigit || ch == '_')

  private def rawTypeName(typeDescription: String): String =
    typeDescription.takeWhile(_ != '<')

  private def isDtoContractName(name: String): Boolean =
    dtoContractSuffixes.exists(name.endsWith)

  private def isRequestResponseContractName(name: String): Boolean =
    requestResponseContractSuffixes.exists(name.endsWith)

  private def enclosingDtoContractClass(node: Node): Option[ClassOrInterfaceDeclaration] =
    outermostEnclosingClass(node).filter(owner => isDtoContractName(owner.getNameAsString))

  private def isDtoContractClassOrNestedBean(classDeclaration: ClassOrInterfaceDeclaration): Boolean =
    isDtoContractName(classDeclaration.getNameAsString) ||
    outermostEnclosingClass(classDeclaration).exists(owner => isDtoContractName(owner.getNameAsString))

  private def isNotNullAnnotated(fieldDeclaration: FieldDeclaration): Boolean =
    fieldDeclaration.getAnnotations.asScala.exists(_.getNameAsString == "NotNull")

  private def isContainerTypeText(typeText: String): Boolean =
    val rawType = rawTypeName(typeText)
    Set("List", "Set", "Collection", "Map", "Optional").exists(rawType.endsWith)

  private def isBooleanTypeText(typeText: String): Boolean =
    val rawType = rawTypeName(typeText)
    rawType == "boolean" || rawType.endsWith("Boolean")

  private def isNonContainerObjectType(fieldType: Type): Boolean =
    !fieldType.isPrimitiveType &&
    !fieldType.isArrayType &&
    !isBooleanTypeText(fieldType.asString) &&
    !isContainerTypeText(fieldType.asString)

  private def hasAnnotation(node: Node, annotationName: String): Boolean =
    node match
      case fieldDeclaration: FieldDeclaration =>
        fieldDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
      case methodDeclaration: MethodDeclaration =>
        methodDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
      case parameter: Parameter =>
        parameter.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
      case enumConstantDeclaration: EnumConstantDeclaration =>
        enumConstantDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
      case _ =>
        false

  private def annotationStringValue(annotation: AnnotationExpr, names: Set[String] = Set("name", "value")): Option[String] =
    annotation match
      case normalAnnotationExpr: NormalAnnotationExpr =>
        normalAnnotationExpr.getPairs.asScala.toSeq.collectFirst(Function.unlift { pair =>
          Option.when(names.contains(pair.getNameAsString)) {
            pair.getValue match
              case literal: LiteralStringValueExpr => Some(literal.getValue)
              case _ => None
          }.flatten
        })
      case annotationExpr if annotationExpr.isSingleMemberAnnotationExpr =>
        annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
          case literal: LiteralStringValueExpr => Some(literal.getValue)
          case _ => None
      case _ =>
        None

  private def annotationStringValue(node: Node, annotationName: String): Option[String] =
    val annotations = node match
      case fieldDeclaration: FieldDeclaration => fieldDeclaration.getAnnotations.asScala.toSeq
      case parameter: Parameter => parameter.getAnnotations.asScala.toSeq
      case enumConstantDeclaration: EnumConstantDeclaration => enumConstantDeclaration.getAnnotations.asScala.toSeq
      case _ => Nil

    annotations.find(_.getNameAsString == annotationName).flatMap(annotationStringValue(_))

  private def hasSerializedContractAnnotation(fieldDeclaration: FieldDeclaration): Boolean =
    hasAnnotation(fieldDeclaration, "Property") || hasAnnotation(fieldDeclaration, "QueryParam")

  private def enclosingWebServiceInterface(methodDeclaration: MethodDeclaration): Option[ClassOrInterfaceDeclaration] =
    methodDeclaration.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala
      .filter(owner => owner.isInterface && owner.getNameAsString.endsWith("WebService"))

  private def isWebServiceMethod(methodDeclaration: MethodDeclaration): Boolean =
    enclosingWebServiceInterface(methodDeclaration).nonEmpty

  private def httpMethodAnnotations(methodDeclaration: MethodDeclaration): Seq[String] =
    methodDeclaration.getAnnotations.asScala.toSeq.map(_.getNameAsString).filter(webserviceHttpMethodAnnotations.contains)

  private def hasPathAnnotation(methodDeclaration: MethodDeclaration): Boolean =
    methodDeclaration.getAnnotations.asScala.exists(_.getNameAsString == "Path")

  private def pathVariables(pathValue: String): Set[String] =
    """:([A-Za-z_][A-Za-z0-9_]*)""".r.findAllMatchIn(pathValue).map(_.group(1)).toSet

  private def pathParamName(parameter: Parameter): Option[String] =
    annotationStringValue(parameter, "PathParam")

  private def isPathParam(parameter: Parameter): Boolean =
    hasAnnotation(parameter, "PathParam")

  private def isQueryParam(parameter: Parameter): Boolean =
    hasAnnotation(parameter, "QueryParam")

  private def requestBeanParameters(methodDeclaration: MethodDeclaration): Seq[Parameter] =
    methodDeclaration.getParameters.asScala.toSeq.filterNot(parameter => isPathParam(parameter) || isQueryParam(parameter))

  private def classDeclarationBySimpleName(fileIndex: JavaLintFileIndex, simpleName: String): Option[ClassOrInterfaceDeclaration] =
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq
      .find(_.getNameAsString == simpleName)

  private def resolvedClassDeclaration(parameter: Parameter, fileIndex: JavaLintFileIndex): Option[ClassOrInterfaceDeclaration] =
    classDeclarationBySimpleName(fileIndex, parameter.getType.asString).orElse {
      Try(parameter.getType.resolve()).toOption
        .filter(_.isReferenceType)
        .flatMap(_.asReferenceType().getTypeDeclaration.toScala)
        .flatMap(_.toAst(classOf[ClassOrInterfaceDeclaration]).toScala)
    }

  private def nonStaticFields(classDeclaration: ClassOrInterfaceDeclaration): Seq[FieldDeclaration] =
    classDeclaration.getFields.asScala.toSeq.filterNot(_.isStatic)

  private def rawTypeText(typeText: String): String =
    rawTypeName(typeText).split("\\.").lastOption.getOrElse(typeText)

  private def isComplexQueryParamType(fieldType: Type): Boolean =
    val rawType = rawTypeText(fieldType.asString)

    fieldType.isArrayType ||
    Set("List", "Set", "Collection", "Map", "Optional").contains(rawType) ||
    requestResponseContractSuffixes.exists(rawType.endsWith)

  private def serializedNamesFromField(fieldDeclaration: FieldDeclaration, ownerName: String): Seq[SerializedContractName] =
    val serializedNameOpt =
      annotationStringValue(fieldDeclaration, "Property").map("Property" -> _)
        .orElse(annotationStringValue(fieldDeclaration, "QueryParam").map("QueryParam" -> _))

    serializedNameOpt.toSeq.flatMap { case (annotationName, serializedName) =>
      fieldDeclaration.getVariables.asScala.toSeq.map(variable =>
        SerializedContractName(fieldDeclaration, ownerName, variable.getNameAsString, serializedName, annotationName)
      )
    }

  private def serializedNamesFromEnumConstant(
    enumConstantDeclaration: EnumConstantDeclaration,
    ownerName: String
  ): Seq[SerializedContractName] =
    annotationStringValue(enumConstantDeclaration, "Property").toSeq.map(serializedName =>
      SerializedContractName(enumConstantDeclaration, ownerName, enumConstantDeclaration.getNameAsString, serializedName, "Property")
    )

  private def cacheReceiverNames(fileIndex: JavaLintFileIndex): Set[String] =
    fileIndex.fieldDeclarations.flatMap { fieldDeclaration =>
      Option.when(rawTypeText(fieldDeclaration.getElementType.asString) == "Cache") {
        fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString)
      }.getOrElse(Nil)
    }.toSet

  private def isCacheGetCall(methodCallExpr: MethodCallExpr, fileIndex: JavaLintFileIndex): Boolean =
    methodCallExpr.getNameAsString == "get" &&
    methodCallExpr.getArguments.size() == 2 &&
    (
      methodCallExpr.getScope.toScala
        .flatMap(resolvedExpressionTypeDescription)
        .exists(typeDescription => rawTypeText(typeDescription) == "Cache") ||
      directReceiverName(methodCallExpr).exists(cacheReceiverNames(fileIndex).contains)
    )

  private def expressionReturnsNull(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NullLiteralExpr => true
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "orElse" &&
        methodCallExpr.getArguments.size() == 1 &&
        isNullLiteral(methodCallExpr.getArgument(0))
      case _ =>
        false

  private def lambdaReturnsNull(lambdaExpr: LambdaExpr): Boolean =
    lambdaExpr.getBody match
      case expressionStmt: ExpressionStmt =>
        expressionReturnsNull(expressionStmt.getExpression)
      case blockStmt: BlockStmt =>
        blockStmt.findAll(classOf[ReturnStmt]).asScala.exists(returnStmt =>
          returnStmt.getExpression.toScala.exists(expressionReturnsNull)
        )
      case _ =>
        false

  private def dtoTypeNames(typeText: String): Seq[String] =
    "[A-Z][A-Za-z0-9_]*".r
      .findAllMatchIn(typeText)
      .map(_.matched)
      .filter(isRequestResponseContractName)
      .toSeq

  private def boundaryDtoTypeMatch(
    methodDeclaration: MethodDeclaration,
    dtoTypeName: String,
    ownerName: String
  ): Option[BoundaryDtoTypeMatch] =
    val isBoBoundary = ownerName.startsWith("BO") || methodDeclaration.getNameAsString.startsWith("bo")
    val isBoDto = dtoTypeName.startsWith("BO")

    if isBoBoundary && !isBoDto then
      Some(BoundaryDtoTypeMatch(methodDeclaration, dtoTypeName, s"$ownerName.${methodDeclaration.getNameAsString}", "use a BO-specific request/response DTO"))
    else if !isBoBoundary && isBoDto then
      Some(BoundaryDtoTypeMatch(methodDeclaration, dtoTypeName, s"$ownerName.${methodDeclaration.getNameAsString}", "use a non-BO/AJAX request/response DTO"))
    else
      None

  private def boundaryDtoTypeMatches(methodDeclaration: MethodDeclaration): Seq[BoundaryDtoTypeMatch] =
    methodDeclaration.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala.toSeq
      .filter(owner => owner.getNameAsString.endsWith("WebService"))
      .flatMap { owner =>
        val ownerName = owner.getNameAsString
        val returnTypeNames = dtoTypeNames(methodDeclaration.getType.asString)
        val parameterTypeNames = methodDeclaration.getParameters.asScala.toSeq.flatMap(parameter => dtoTypeNames(parameter.getType.asString))
        (returnTypeNames ++ parameterTypeNames).distinct.flatMap(boundaryDtoTypeMatch(methodDeclaration, _, ownerName))
      }

  private def isPluralLikeWord(word: String): Boolean =
    val normalizedWord = word.toLowerCase
    irregularPluralNames.contains(normalizedWord) ||
    (
      normalizedWord.endsWith("s") &&
      !normalizedWord.endsWith("ss") &&
      !singularSWordAllowlist.contains(normalizedWord)
    )

  private def isPluralLikeName(name: String): Boolean =
    val normalizedName = name.toLowerCase
    normalizedName.endsWith("s") || irregularPluralNames.contains(normalizedName)

  private def identifierStartsLower(value: String): Boolean =
    value.headOption.exists(_.isLower)

  private def identifierStartsUpper(value: String): Boolean =
    value.headOption.exists(_.isUpper)

  private def identifierSegments(value: String): Seq[String] =
    value.split("\\.").toSeq.filter(_.nonEmpty)

  private def isIdentifier(value: String): Boolean =
    value.nonEmpty &&
    (value.head.isLetter || value.head == '_') &&
    value.forall(ch => ch.isLetterOrDigit || ch == '_' || ch == '$')

  private def looksLikeFullyQualifiedTypeOwnerText(value: String): Boolean =
    val segments = identifierSegments(value)
    val firstTypeIndex = segments.indexWhere(identifierStartsUpper)

    segments.size >= 2 &&
    firstTypeIndex >= 1 &&
    segments.take(firstTypeIndex).forall(identifierStartsLower) &&
    segments.drop(firstTypeIndex).forall(isIdentifier)

  private def looksLikeFullyQualifiedMemberAccessText(value: String): Boolean =
    val segments = identifierSegments(value)
    segments.size >= 3 &&
    looksLikeFullyQualifiedTypeOwnerText(segments.dropRight(1).mkString(".")) &&
    isIdentifier(segments.last)

  private def isMethodScope(node: Node): Boolean =
    node.getParentNode.toScala.exists {
      case parentMethodCall: MethodCallExpr =>
        parentMethodCall.getScope.toScala.contains(node)
      case parentMethodReference: MethodReferenceExpr =>
        parentMethodReference.getScope == node
      case _ =>
        false
    }

  private def isMethodReferenceScopeType(node: Node): Boolean =
    node.getParentNode.toScala.exists(_.getParentNode.toScala.exists(_.isInstanceOf[MethodReferenceExpr]))

  private def containerNamingKind(typeDescription: String): Option[ContainerNamingKind] =
    rawTypeName(typeDescription) match
      case rawType if rawType.endsWith("Optional") => Some(ContainerNamingKind.Optional)
      case rawType if rawType.endsWith("Map") => Some(ContainerNamingKind.Map)
      case rawType if rawType.endsWith("List") || rawType.endsWith("Set") || rawType.endsWith("Collection") =>
        Some(ContainerNamingKind.Collection)
      case _ =>
        None

  private def normalizedCamelWords(value: String): Seq[String] =
    camelWords(value).map(word =>
      if word.isEmpty then word
      else if word.forall(_.isUpper) then word
      else s"${word.head.toUpper}${word.tail}"
    )

  private def stripKnownAccessorPrefix(name: String): String =
    accessorLikePrefixes.find(prefix => name.startsWith(prefix) && name.length > prefix.length && name(prefix.length).isUpper) match
      case Some(prefix) => name.drop(prefix.length)
      case None => name

  private def mapNameCoreWords(name: String): Seq[String] =
    normalizedCamelWords(name.stripSuffix("Map"))

  private def hasByKeyDimension(words: Seq[String]): Boolean =
    words.indexWhere(_.equalsIgnoreCase("By")) match
      case index if index >= 0 && index < words.size - 1 => true
      case _ => false

  private def hasExplicitMapKeyDimensionShape(name: String): Boolean =
    val words = mapNameCoreWords(name)
    hasByKeyDimension(words) || words.exists(word => mapKeyDimensionTokens.contains(word.toLowerCase))

  private def inferredMapKeyDimension(variable: VariableDeclarator): Option[MapKeyDimension] =
    variable.getInitializer.toScala.flatMap(inferMapKeyDimensionFromExpression)

  private def inferMapKeyDimensionFromExpression(expression: Expression): Option[MapKeyDimension] =
    unwrapExpression(expression) match
      case methodCall: MethodCallExpr =>
        inferMapKeyDimensionFromMethodName(methodCall.getNameAsString)
          .orElse(inferMapKeyDimensionFromCollectCall(methodCall))
      case _ =>
        None

  private def inferMapKeyDimensionFromMethodName(methodName: String): Option[MapKeyDimension] =
    val words = normalizedCamelWords(stripKnownAccessorPrefix(methodName))
    val wordsWithoutMap =
      if words.lastOption.contains("Map") then words.dropRight(1)
      else words

    wordsWithoutMap.indexWhere(_.equalsIgnoreCase("By")) match
      case index if index >= 0 && index < wordsWithoutMap.size - 1 =>
        Some(MapKeyDimension(wordsWithoutMap.drop(index + 1)))
      case _ =>
        val explicitIndex = wordsWithoutMap.lastIndexWhere(word => mapKeyDimensionTokens.contains(word.toLowerCase))
        Option.when(explicitIndex >= 0) {
          val startIndex = math.max(0, explicitIndex - 1)
          MapKeyDimension(wordsWithoutMap.slice(startIndex, explicitIndex + 1))
        }

  private def inferMapKeyDimensionFromCollectCall(collectCall: MethodCallExpr): Option[MapKeyDimension] =
    Option.when(collectCall.getNameAsString == "collect" && collectCall.getArguments.size() == 1) {
      unwrapExpression(collectCall.getArgument(0))
    }.collect {
      case collectorFactory: MethodCallExpr if isCollectorsMapFactoryCall(collectorFactory) => collectorFactory
    }.flatMap(collectorFactory =>
      Option.when(collectorFactory.getArguments.size() >= 1)(collectorFactory.getArgument(0))
        .flatMap(inferMapKeyDimensionFromKeyExtractor)
    )

  private def isCollectorsMapFactoryCall(methodCall: MethodCallExpr): Boolean =
    Set("toMap", "groupingBy").contains(methodCall.getNameAsString) &&
    methodCall.getScope.toScala.exists(scope =>
      scope.toString == "Collectors" || scope.toString.endsWith(".Collectors")
    )

  private def inferMapKeyDimensionFromKeyExtractor(expression: Expression): Option[MapKeyDimension] =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr =>
        lambdaReturnExpression(lambdaExpr).flatMap(inferMapKeyDimensionFromKeyExtractor)
      case methodReferenceExpr: MethodReferenceExpr =>
        inferMapKeyDimensionFromMemberName(methodReferenceExpr.getIdentifier)
      case fieldAccessExpr: FieldAccessExpr =>
        inferMapKeyDimensionFromMemberName(fieldAccessExpr.getNameAsString)
      case methodCallExpr: MethodCallExpr =>
        inferMapKeyDimensionFromMemberName(methodCallExpr.getNameAsString)
      case nameExpr: NameExpr =>
        inferMapKeyDimensionFromMemberName(nameExpr.getNameAsString)
      case _ =>
        None

  private def lambdaReturnExpression(lambdaExpr: LambdaExpr): Option[Expression] =
    lambdaExpr.getBody match
      case expressionStmt: ExpressionStmt =>
        Some(expressionStmt.getExpression)
      case blockStmt: BlockStmt =>
        blockStmt.getStatements.asScala.toSeq match
          case Seq(returnStmt: ReturnStmt) => returnStmt.getExpression.toScala
          case _ => None
      case _ =>
        None

  private def inferMapKeyDimensionFromMemberName(memberName: String): Option[MapKeyDimension] =
    val words = normalizedCamelWords(stripKnownAccessorPrefix(memberName))
    Option.when(words.nonEmpty && words.exists(word => mapKeyDimensionTokens.contains(word.toLowerCase))) {
      MapKeyDimension(words)
    }

  private def variableNameContainsMapKeyDimension(variableName: String, keyDimension: MapKeyDimension): Boolean =
    val normalizedName = variableName.stripSuffix("Map").toLowerCase
    val compactDimension = keyDimension.compactName.toLowerCase
    normalizedName.contains(compactDimension) || normalizedName.contains(s"by$compactDimension")

  private def suggestedMapVariableName(variableName: String, keyDimensionOpt: Option[MapKeyDimension]): Option[String] =
    val hasMapSuffix = variableName.endsWith("Map")
    val inferredFromName = hasExplicitMapKeyDimensionShape(variableName)
    keyDimensionOpt match
      case Some(keyDimension) if !variableNameContainsMapKeyDimension(variableName, keyDimension) =>
        val baseName = variableName.stripSuffix("Map")
        val explicitBaseName = if inferredFromName then baseName else s"$baseName${keyDimension.compactName}"
        Some(s"${explicitBaseName}Map")
      case None if !hasMapSuffix =>
        Some(s"${variableName}Map")
      case _ =>
        None

  private def mapNamingExpectation(variableName: String, keyDimensionOpt: Option[MapKeyDimension]): String =
    val missingMapSuffix = !variableName.endsWith("Map")
    val missingKeyDimension = !hasExplicitMapKeyDimensionShape(variableName) ||
      keyDimensionOpt.exists(keyDimension => !variableNameContainsMapKeyDimension(variableName, keyDimension))
    val guidance = suggestedMapVariableName(variableName, keyDimensionOpt)
      .map(suggestedName => s"; prefer '$suggestedName'-style naming")
      .getOrElse("")
    val dimensionDetail = keyDimensionOpt
      .filter(keyDimension => !variableNameContainsMapKeyDimension(variableName, keyDimension))
      .map(keyDimension => s" for the ${keyDimension.displayName} lookup")
      .getOrElse("")

    (missingMapSuffix, missingKeyDimension) match
      case (true, true) =>
        s"rename with a Map suffix and explicit lookup dimension$dimensionDetail$guidance"
      case (true, false) =>
        s"rename with a Map suffix$guidance"
      case (false, true) =>
        s"rename with an explicit lookup dimension$dimensionDetail$guidance"
      case (false, false) =>
        "rename with a Map suffix and explicit lookup dimension"

  private def resolvedTypeDescription(variable: VariableDeclarator): Option[String] =
    Try(variable.getType.resolve()).toOption.map(resolvedType =>
      Try(resolvedType.describe()).toOption.getOrElse(resolvedType.toString)
    )

  private def containerNamingMatch(variable: VariableDeclarator, ownerLabel: String): Option[ContainerNamingMatch] =
    val variableName = variable.getNameAsString

    Option.when(!isAllCapsConstant(variableName)) {
      resolvedTypeDescription(variable)
        .flatMap(typeDescription =>
          containerNamingKind(typeDescription).flatMap { kind =>
            kind match
              case ContainerNamingKind.Optional =>
                Option.when(!variableName.endsWith("Opt")) {
                  ContainerNamingMatch(variable, variableName, typeDescription, kind, ownerLabel, "rename with an Opt suffix")
                }
              case ContainerNamingKind.Map =>
                val keyDimensionOpt = inferredMapKeyDimension(variable)
                val conforms = variableName.endsWith("Map") &&
                  hasExplicitMapKeyDimensionShape(variableName) &&
                  keyDimensionOpt.forall(keyDimension => variableNameContainsMapKeyDimension(variableName, keyDimension))

                Option.when(!conforms) {
                  ContainerNamingMatch(
                    variable,
                    variableName,
                    typeDescription,
                    kind,
                    ownerLabel,
                    mapNamingExpectation(variableName, keyDimensionOpt)
                  )
                }
              case ContainerNamingKind.Collection =>
                Option.when(!isPluralLikeName(variableName)) {
                  ContainerNamingMatch(variable, variableName, typeDescription, kind, ownerLabel, "rename to a plural-like collection name")
                }
          }
        )
    }.flatten

  private def containerNamingFinding(context: JavaLintContext, matchResult: ContainerNamingMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "container-type-postfix-naming",
      message =
        s"${matchResult.ownerLabel} '${matchResult.variableName}' has type '${matchResult.typeDescription}'; ${matchResult.expectation}"
    )

  private def pathAnnotationValue(annotation: AnnotationExpr): Option[String] =
    annotation match
      case normalAnnotationExpr: NormalAnnotationExpr if normalAnnotationExpr.getNameAsString == "Path" =>
        normalAnnotationExpr.getPairs.asScala.toSeq.collectFirst(Function.unlift { pair =>
          Option.when(pair.getNameAsString == "value") {
            pair.getValue match
              case literal: LiteralStringValueExpr => Some(literal.getValue)
              case _ => None
          }.flatten
        })
      case annotationExpr if annotationExpr.getNameAsString == "Path" && annotationExpr.isSingleMemberAnnotationExpr =>
        annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
          case literal: LiteralStringValueExpr => Some(literal.getValue)
          case _ => None
      case _ =>
        None

  private def singlePluralListMethodResource(methodName: String): Option[String] =
    Option.when(methodName.startsWith("list"))(methodName.stripPrefix("list"))
      .filter(_.nonEmpty)
      .flatMap { resource =>
        val resourceWords = camelWords(resource)
        Option.when(resourceWords.size == 1 && isPluralLikeWord(resourceWords.head))(resourceWords.head)
      }

  private def singlePluralListDtoResource(className: String): Option[String] =
    Option.when(className.startsWith("List"))(className.stripPrefix("List"))
      .filter(_.nonEmpty)
      .flatMap { resourceAndSuffix =>
        listContractDtoSuffixes.to(LazyList).flatMap { suffix =>
          Option.when(resourceAndSuffix.endsWith(suffix)) {
            resourceAndSuffix.stripSuffix(suffix)
          }.filter(_.nonEmpty)
        }.headOption
      }
      .flatMap { resource =>
        val resourceWords = camelWords(resource)
        Option.when(resourceWords.size == 1 && isPluralLikeWord(resourceWords.head))(resourceWords.head)
      }

  private def pluralizedListPathResource(pathValue: String): Option[String] =
    val segments = pathValue.split('/').toSeq.filter(_.nonEmpty)

    Option.when(segments.lastOption.contains("list") && segments.size >= 2) {
      segments(segments.size - 2)
    }.filter(segment => segment.forall(ch => ch.isLower || ch.isDigit))
      .filter(isPluralLikeWord)

  private def isBeginTransactionCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "beginTransaction" && methodCallExpr.getArguments.isEmpty
      case _ =>
        false

  private def transactionVariables(tryStmt: TryStmt): Seq[VariableDeclarator] =
    tryStmt.getResources.asScala.toSeq.flatMap {
      case variableDeclarationExpr: VariableDeclarationExpr =>
        variableDeclarationExpr.getVariables.asScala.toSeq.filter(variable =>
          variable.getInitializer.toScala.exists(isBeginTransactionCall)
        )
      case _ =>
        Nil
    }

  private def hasCommitCall(tryStmt: TryStmt, variableName: String): Boolean =
    tryStmt.getTryBlock.findAll(classOf[MethodCallExpr]).asScala.exists { methodCallExpr =>
      methodCallExpr.getNameAsString == "commit" && directReceiverName(methodCallExpr).contains(variableName)
    }

  private def lambdaOwningMethodName(lambdaExpr: LambdaExpr): Option[String] =
    Iterator
      .iterate(lambdaExpr.getParentNode.toScala)(_.flatMap(_.getParentNode.toScala))
      .takeWhile(_.nonEmpty)
      .flatten
      .collectFirst {
        case methodCallExpr: MethodCallExpr
            if methodCallExpr.getArguments.asScala.exists(_ == lambdaExpr) =>
          methodCallExpr.getNameAsString
      }

  private def injectedDependencyFields(serviceClass: ClassOrInterfaceDeclaration): Set[String] =
    serviceClass.getFields.asScala.toSeq
      .filter(_.getAnnotations.asScala.exists(_.getNameAsString == "Inject"))
      .flatMap(_.getVariables.asScala.toSeq.map(_.getNameAsString))
      .toSet

  private val narrativeDocStopWords = Set(
    "the", "a", "an", "this", "that", "of", "for", "and", "or", "is", "are", "be", "to", "in", "on", "with", "by",
    "class", "interface", "record", "represents", "represent", "holds", "hold", "contains", "contain", "wraps", "wrap",
    "simple", "basic", "plain", "general", "model", "data", "object", "wrapper", "holder", "entry", "item"
  )

  private def narrativeJavadocRestates(content: String, className: String): Boolean =
    val withoutTags = content.linesIterator.filterNot(_.trim.startsWith("@")).mkString(" ")
    val withoutHtml = withoutTags.replaceAll("<[^>]*>", " ")
    val words = """\b[a-zA-Z]{2,}\b""".r.findAllIn(withoutHtml).map(_.toLowerCase).toSet
    words.nonEmpty && words.subsetOf(camelWords(className).map(_.toLowerCase).toSet ++ narrativeDocStopWords)

  private def stringLiteralValue(expression: Expression): Option[String] =
    expression match
      case literal: StringLiteralExpr => Some(literal.getValue)
      case literal: TextBlockLiteralExpr => Some(literal.getValue)
      case _ => None

  private val stringComparisonMethodNames = Set("equals", "equalsIgnoreCase")

  private def literalComparisonTargets(compilationUnit: CompilationUnit): Map[String, Set[String]] =
    val comparisons = compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq
      .filter(call => stringComparisonMethodNames.contains(call.getNameAsString))
      .flatMap { call =>
        val argument = call.getArguments.asScala.headOption
        val scope = call.getScope.toScala
        val literalOnRight = for
          value <- argument.flatMap(stringLiteralValue).toSeq
          receiver <- scope.flatMap(directReceiverName).toSeq
        yield receiver -> value
        val literalOnLeft = for
          value <- scope.flatMap(stringLiteralValue).toSeq
          receiver <- argument.flatMap(directReceiverName).toSeq
        yield receiver -> value
        literalOnRight ++ literalOnLeft
      }
    val switchCases = compilationUnit.findAll(classOf[SwitchStmt]).asScala.toSeq.flatMap { switchStmt =>
      directReceiverName(switchStmt.getSelector).toSeq.flatMap { name =>
        switchStmt.getEntries.asScala.toSeq.flatMap { entry =>
          entry.getLabels.asScala.toSeq.flatMap(stringLiteralValue).map(literal => name -> literal)
        }
      }
    }
    (comparisons ++ switchCases).groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap

  private def methodSqlContext(method: MethodDeclaration): MethodSqlContext =
    val variableInitializers = method.findAll(classOf[VariableDeclarator]).asScala.toSeq.flatMap { variable =>
      variable.getInitializer.toScala.map(initializer => (variable.getNameAsString, lineOf(variable), initializer))
    }.groupBy(_._1).view.mapValues(_.map { case (_, line, initializer) => (line, initializer) }.sortBy(_._1)).toMap

    val stringBuilderDeclarations = method.findAll(classOf[VariableDeclarator]).asScala.toSeq.flatMap { variable =>
      variable.getInitializer.toScala.collect {
        case objectCreationExpr: ObjectCreationExpr if objectCreationExpr.getType.getNameAsString == "StringBuilder" =>
          val initialValue = Option.when(objectCreationExpr.getArguments.size() >= 1)(objectCreationExpr.getArgument(0))
          variable.getNameAsString -> (lineOf(variable), initialValue)
      }
    }.toMap

    val stringBuilderAppends = method.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { methodCallExpr =>
      Option.when(
        methodCallExpr.getNameAsString == "append" && methodCallExpr.getArguments.size() == 1
      ) {
        directReceiverName(methodCallExpr)
          .filter(stringBuilderDeclarations.contains)
          .map(builderName => builderName -> (lineOf(methodCallExpr), methodCallExpr.getArgument(0)))
      }.flatten
    }.groupBy(_._1).view.mapValues(_.map(_._2).sortBy(_._1)).toMap

    MethodSqlContext(variableInitializers, stringBuilderDeclarations, stringBuilderAppends)

  private def isSqlDatabaseCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getArguments.size() >= 1 &&
    Set("select", "selectOne", "execute").contains(methodCallExpr.getNameAsString) &&
    methodCallExpr.getScope.toScala.exists {
      case nameExpr: NameExpr =>
        nameExpr.getNameAsString == "database" || nameExpr.getNameAsString.endsWith("Repository")
      case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
        fieldAccessExpr.getNameAsString == "database" || fieldAccessExpr.getNameAsString.endsWith("Repository")
      case _ =>
        false
    }

  private def isDatabaseExecuteCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "execute" &&
    methodCallExpr.getArguments.size() >= 1 &&
    directReceiverName(methodCallExpr).contains("database")

  private def isStringsFormatCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "format" &&
    methodCallExpr.getArguments.size() >= 1 &&
    methodCallExpr.getScope.toScala.exists(_.toString == "Strings")

  private def isCollectorsJoiningCommaCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "joining" &&
        methodCallExpr.getArguments.size() == 1 &&
        methodCallExpr.getScope.toScala.exists(_.toString == "Collectors") &&
        (methodCallExpr.getArgument(0) match
          case literalStringValueExpr: LiteralStringValueExpr => literalStringValueExpr.getValue == ","
          case _ => false)
      case _ =>
        false

  private def methodCallWithScope(methodCallExpr: MethodCallExpr, name: String): Option[MethodCallExpr] =
    methodCallExpr.getScope.toScala.collect {
      case innerMethodCallExpr: MethodCallExpr if innerMethodCallExpr.getNameAsString == name =>
        innerMethodCallExpr
    }

  private def literalValues(expression: Expression): Seq[String] =
    expression.findAll(classOf[LiteralStringValueExpr]).asScala.toSeq.map(_.getValue)

  private def isManualPlaceholderCollector(methodCallExpr: MethodCallExpr): Boolean =
    Option.when(
      methodCallExpr.getNameAsString == "collect" &&
      methodCallExpr.getArguments.size() == 1 &&
      isCollectorsJoiningCommaCall(methodCallExpr.getArgument(0))
    )(methodCallExpr)
      .flatMap(methodCallWithScope(_, "map"))
      .flatMap(mapCall =>
        Option.when(mapCall.getArguments.size() == 1)(mapCall.getArgument(0)).flatMap(mapLambdaFieldExpression)
      )
      .exists { lambdaBody =>
        val lambdaLiteralValues = literalValues(lambdaBody)
        val lambdaText = lambdaBody.toString
        lambdaLiteralValues.contains("?") ||
        lambdaLiteralValues.contains("\"") ||
        lambdaLiteralValues.contains("'") ||
        lambdaText.contains("?") ||
        lambdaText.contains("\"") ||
        lambdaText.contains("\\\"") ||
        lambdaText.contains("'")
      }

  private def isTableAnnotationNameCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "name" &&
    methodCallExpr.getArguments.isEmpty &&
    methodCallExpr.getScope.toScala.exists {
      case innerMethodCallExpr: MethodCallExpr =>
        innerMethodCallExpr.getNameAsString == "getAnnotation" &&
        innerMethodCallExpr.getArguments.size() == 1 &&
        innerMethodCallExpr.getArgument(0).toString == "Table.class" &&
        innerMethodCallExpr.getScope.toScala.exists(_.toString.endsWith(".class"))
      case _ =>
        false
    }

  private def latestVariableInitializer(
    methodSqlContext: MethodSqlContext,
    variableName: String,
    cutoffLine: Int
  ): Option[Expression] =
    methodSqlContext.localVariableInitializers
      .getOrElse(variableName, Nil)
      .filter { case (line, _) => line <= cutoffLine }
      .lastOption
      .map(_._2)

  private def stringBuilderAnalysis(
    methodSqlContext: MethodSqlContext,
    builderName: String,
    cutoffLine: Int,
    seenBuilders: Set[String],
    seenVariables: Set[String]
  ): SqlStringAnalysis =
    if seenBuilders.contains(builderName) then SqlStringAnalysis.empty
    else
      val initialValueAnalysis = methodSqlContext.stringBuilderInitializers
        .get(builderName)
        .filter { case (line, _) => line <= cutoffLine }
        .flatMap(_._2)
        .map(expression => sqlStringAnalysis(expression, methodSqlContext, cutoffLine, seenVariables, seenBuilders + builderName))
        .getOrElse(SqlStringAnalysis.empty)

      methodSqlContext.stringBuilderAppends
        .getOrElse(builderName, Nil)
        .filter { case (line, _) => line <= cutoffLine }
        .foldLeft(initialValueAnalysis) { case (acc, (_, appendExpression)) =>
          acc.combine(sqlStringAnalysis(appendExpression, methodSqlContext, cutoffLine, seenVariables, seenBuilders + builderName))
        }

  private def sqlStringAnalysis(
    expression: Expression,
    methodSqlContext: MethodSqlContext,
    cutoffLine: Int,
    seenVariables: Set[String] = Set.empty,
    seenBuilders: Set[String] = Set.empty
  ): SqlStringAnalysis =
    val expressionLine = lineOf(expression)
    val analysisCutoff = if expressionLine >= 0 then math.min(cutoffLine, expressionLine) else cutoffLine

    unwrapExpression(expression) match
      case literalStringValueExpr: LiteralStringValueExpr =>
        SqlStringAnalysis(textFragments = Seq(literalStringValueExpr.getValue))
      case nameExpr: NameExpr =>
        val variableName = nameExpr.getNameAsString
        if seenVariables.contains(variableName) then SqlStringAnalysis.empty
        else
          latestVariableInitializer(methodSqlContext, variableName, analysisCutoff)
            .map(initializer => sqlStringAnalysis(initializer, methodSqlContext, analysisCutoff, seenVariables + variableName, seenBuilders))
            .getOrElse(SqlStringAnalysis.empty)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.PLUS =>
        sqlStringAnalysis(binaryExpr.getLeft, methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
          .combine(sqlStringAnalysis(binaryExpr.getRight, methodSqlContext, analysisCutoff, seenVariables, seenBuilders))
      case methodCallExpr: MethodCallExpr if isStringsFormatCall(methodCallExpr) =>
        val templateAnalysis = sqlStringAnalysis(methodCallExpr.getArgument(0), methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
        methodCallExpr.getArguments.asScala.toSeq.drop(1).foldLeft(templateAnalysis) { case (acc, argument) =>
          acc.combine(sqlStringAnalysis(argument, methodSqlContext, analysisCutoff, seenVariables, seenBuilders))
        }
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "toString" &&
             methodCallExpr.getArguments.isEmpty =>
        methodCallExpr.getScope.toScala.flatMap(directReceiverName) match
          case Some(builderName) if methodSqlContext.stringBuilderInitializers.contains(builderName) =>
            stringBuilderAnalysis(methodSqlContext, builderName, analysisCutoff, seenBuilders, seenVariables)
          case _ =>
            SqlStringAnalysis.empty
      case methodCallExpr: MethodCallExpr if isManualPlaceholderCollector(methodCallExpr) =>
        SqlStringAnalysis(hasManualPlaceholderText = true)
      case methodCallExpr: MethodCallExpr if isTableAnnotationNameCall(methodCallExpr) =>
        SqlStringAnalysis(hasTableNameReflection = true)
      case _ =>
        SqlStringAnalysis.empty

  private def normalizedSql(text: String): String =
    text.replaceAll("\\s+", " ").trim

  private def looksLikeSql(text: String): Boolean =
    val normalized = normalizedSql(text).toUpperCase
    normalized.startsWith("SELECT ") ||
    normalized.startsWith("DELETE FROM ") ||
    normalized.startsWith("UPDATE ") ||
    normalized.startsWith("INSERT INTO ")

  private def containsWildcardSelect(sqlText: String): Boolean =
    normalizedSql(sqlText).matches("(?i).*\\bSELECT\\s+\\*\\s+FROM\\b.*")

  private def containsSingleQuote(sqlText: String): Boolean =
    sqlText.contains("'")

  private def isSimpleRepositoryPartialUpdateCandidate(sqlText: String): Boolean =
    val normalized = normalizedSql(sqlText)
    """(?i)^UPDATE\s+[A-Za-z0-9_`]+\s+SET\s+(.+)\s+WHERE\s+(.+)$""".r
      .findFirstMatchIn(normalized)
      .exists { matched =>
        val setClause = matched.group(1)
        val whereClause = matched.group(2)
        val assignments = setClause.split(",").map(_.trim).toSeq

        assignments.nonEmpty &&
        assignments.forall(_.matches("""(?i)^[A-Za-z0-9_`]+\s*=\s*\?$""")) &&
        whereClause.matches("""(?i)^id\s*=\s*\?(\s+AND\s+[A-Za-z0-9_`]+\s*=\s*\?)*$""")
      }

  private def sqlCallExtractions(method: MethodDeclaration): Seq[SqlCallExtraction] =
    val methodContext = methodSqlContext(method)

    methodBody(method).toSeq.flatMap { body =>
      body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
        case methodCallExpr if isSqlDatabaseCall(methodCallExpr) =>
          val sqlAnalysis = sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr))
          Option.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
            SqlCallExtraction(methodCallExpr, sqlAnalysis)
        }
      }.flatten
    }

  private def sqlConstructionAnalyses(method: MethodDeclaration): Seq[(Node, SqlStringAnalysis)] =
    val methodContext = methodSqlContext(method)

    methodBody(method).toSeq.flatMap { body =>
      val stringBuilderAppendAnalyses = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap {
        case methodCallExpr
            if methodCallExpr.getNameAsString == "append" &&
               methodCallExpr.getArguments.size() == 1 &&
               directReceiverName(methodCallExpr).exists(methodContext.stringBuilderInitializers.contains) =>
          val sqlAnalysis = sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr))
          Option.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
            methodCallExpr -> sqlAnalysis
          }
        case _ =>
          Nil
      }

      val stringsFormatAnalyses = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap {
        case methodCallExpr if isStringsFormatCall(methodCallExpr) =>
          val sqlAnalysis = sqlStringAnalysis(methodCallExpr, methodContext, lineOf(methodCallExpr))
          Option.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
            methodCallExpr -> sqlAnalysis
          }
        case _ =>
          Nil
      }

      stringBuilderAppendAnalyses ++ stringsFormatAnalyses
    }

  private def sqlConstructionFinding(
    context: JavaLintContext,
    lineNode: Node,
    rule: String,
    message: String
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(lineNode),
      rule = rule,
      message = message
    )

  private def enumConverterFinding(context: JavaLintContext, matchResult: EnumConverterMatch): LintFinding =
    val replacement = matchResult.defaultExpression match
      case Some(defaultExpression) =>
        s"EnumConverter.valueOfNullable(${matchResult.sourceExpression}, ${matchResult.targetEnumOwner}.class, $defaultExpression)"
      case None =>
        s"EnumConverter.valueOfNullable(${matchResult.sourceExpression}, ${matchResult.targetEnumOwner}.class)"
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-enumconverter-nullable-same-name",
      message = s"nullable same-name enum conversion can use $replacement"
    )

  private def redundantEnumConverterNullGuardFinding(
    context: JavaLintContext,
    matchResult: RedundantEnumConverterNullGuardMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-redundant-enumconverter-null-check",
      message =
        s"EnumConverter.valueOfNullable already handles null for ${matchResult.sourceExpression}; remove the outer null check"
    )

  private def notNullEnumConverterNullableFinding(
    context: JavaLintContext,
    matchResult: NotNullEnumConverterNullableMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-enumconverter-nullable-for-notnull",
      message =
        s"${matchResult.sourceExpression} is proven non-null from ${matchResult.originLabels.mkString("; ")}; " +
          s"use ${matchResult.targetEnumOwner}.valueOf(${matchResult.sourceExpression}.name())"
    )

  private def nullLiftFinding(context: JavaLintContext, matchResult: NullLiftMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-nullutils-null-lift",
      message =
        s"nullable single-transform lift can use NullUtils.orElseNull(${matchResult.sourceExpression}, ...)"
    )

  private def collectionNullEmptyFinding(
    context: JavaLintContext,
    matchResult: CollectionNullEmptyMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-collectionutil-null-empty-check",
      message =
        s"standalone collection null/empty check can use ${matchResult.preferMethod}(${matchResult.collectionExpression})"
    )

  private def safeListFinding(context: JavaLintContext, matchResult: SafeListMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-collectionutil-safe-list",
      message =
        s"nullable list defaulting to List.of() can use CollectionUtil.safeList(${matchResult.listExpression})"
    )

  private def boundaryDtoTypeFinding(context: JavaLintContext, matchResult: BoundaryDtoTypeMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "bo-boundary-dto-separation",
      message =
        s"${matchResult.boundaryLabel} uses '${matchResult.dtoTypeName}'; ${matchResult.expectation}"
    )

  private def containsThrowStatement(statement: Statement): Boolean =
    statement match
      case _: ThrowStmt => true
      case blockStmt: BlockStmt =>
        blockStmt.getStatements.asScala.exists(containsThrowStatement)
      case ifStmt: IfStmt =>
        containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)
      case _ =>
        false

  private def unwrapExpression(expression: Expression): Expression =
    expression match
      case enclosedExpr: EnclosedExpr => unwrapExpression(enclosedExpr.getInner)
      case _ => expression

  private def topLevelAnnotationNames(fieldDeclaration: FieldDeclaration): Set[String] =
    outermostEnclosingClass(fieldDeclaration)
      .map(_.getAnnotations.asScala.map(_.getNameAsString).toSet)
      .getOrElse(Set.empty)

  private def resolvedAnnotatedFieldContract(expression: Expression): Option[AnnotatedFieldContract] =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        Try(fieldAccessExpr.resolve()).toOption.collect {
          case resolvedField: ResolvedFieldDeclaration => resolvedField
        }.flatMap(annotatedFieldContract)
      case nameExpr: NameExpr =>
        Try(nameExpr.resolve()).toOption.collect {
          case resolvedField: ResolvedFieldDeclaration => resolvedField
        }.flatMap(annotatedFieldContract)
      case _ =>
        None

  private def annotatedFieldContract(resolvedField: ResolvedFieldDeclaration): Option[AnnotatedFieldContract] =
    val ownerQualifiedNameOpt = Try(resolvedField.declaringType().getQualifiedName).toOption
    val packageName = Try(resolvedField.declaringType().getPackageName).toOption.getOrElse("")
    val fieldDeclarationOpt =
      resolvedField.toAst(classOf[FieldDeclaration]).toScala.orElse {
        Try(resolvedField.asInstanceOf[JavaParserFieldDeclaration].getWrappedNode).toOption
      }

    for
      ownerQualifiedName <- ownerQualifiedNameOpt
      fieldDeclaration <- fieldDeclarationOpt
      topLevelOwnerQualifiedName = nestedOwnerQualifiedName(packageName, ownerQualifiedName).getOrElse(ownerQualifiedName)
      contract = AnnotatedFieldContract(
        topLevelOwnerQualifiedName = topLevelOwnerQualifiedName,
        ownerQualifiedName = ownerQualifiedName,
        fieldName = resolvedField.getName,
        annotationNames = fieldDeclaration.getAnnotations.asScala.map(_.getNameAsString).toSet,
        sizeMin = sizeMin(fieldDeclaration.getAnnotations.asScala.toSeq),
        topLevelAnnotationNames = topLevelAnnotationNames(fieldDeclaration),
        ownerDisplayName = Option.when(packageName.nonEmpty)(ownerQualifiedName.stripPrefix(s"$packageName.")).getOrElse(ownerQualifiedName)
      )
    yield contract

  private def sizeMin(annotations: Seq[AnnotationExpr]): Option[Int] =
    annotations.collectFirst {
      case annotationExpr: NormalAnnotationExpr if annotationExpr.getNameAsString == "Size" =>
        annotationExpr.getPairs.asScala.collectFirst {
          case pair if pair.getNameAsString == "min" =>
            parseIntLiteral(pair.getValue)
        }.flatten
    }.flatten

  private def parseIntLiteral(expression: Expression): Option[Int] =
    unwrapExpression(expression) match
      case integerLiteralExpr: IntegerLiteralExpr =>
        Try(integerLiteralExpr.asNumber().intValue()).toOption
      case _ =>
        None

  private def blankCheckExpression(methodCallExpr: MethodCallExpr): Option[Expression] =
    Option.when(isBlankCheckCall(methodCallExpr)) {
      if methodCallExpr.getArguments.size() == 1 then methodCallExpr.getArgument(0)
      else methodCallExpr.getScope.toScala.getOrElse(methodCallExpr)
    }

  private def isBlankCheckCall(methodCallExpr: MethodCallExpr): Boolean =
    (methodCallExpr.getNameAsString == "isBlank" &&
      methodCallExpr.getScope.toScala.exists(_.toString == "Strings")) ||
    (methodCallExpr.getNameAsString == "isBlank" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent)

  private def emptyCheckExpression(methodCallExpr: MethodCallExpr): Option[Expression] =
    Option.when(
      methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent
    )(methodCallExpr.getScope.get)

  private def collectDirectValidationMatches(
    expression: Expression,
    memo: JavaLintSemanticMemo
  ): Seq[AnnotationOwnedValidationMatch] =
    unwrapExpression(expression) match
      case binaryExpr: BinaryExpr if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(binaryExpr.getOperator) =>
        collectDirectValidationMatches(binaryExpr.getLeft, memo) ++ collectDirectValidationMatches(binaryExpr.getRight, memo)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.EQUALS =>
        nullCheckCandidate(binaryExpr, memo).toSeq
      case methodCallExpr: MethodCallExpr =>
        directMethodValidationMatch(methodCallExpr).toSeq
      case _ =>
        Nil

  // deterministic null-check slice: consumes the trusted @NotNull provenance query, so direct fields,
  // supported aliases, and source-resolved helper parameters are all covered beyond only *Request owners
  private def nullCheckCandidate(
    binaryExpr: BinaryExpr,
    memo: JavaLintSemanticMemo
  ): Option[AnnotationOwnedValidationMatch] =
    val candidateExpressionOpt =
      if unwrapExpression(binaryExpr.getLeft).isInstanceOf[NullLiteralExpr] then Some(binaryExpr.getRight)
      else if unwrapExpression(binaryExpr.getRight).isInstanceOf[NullLiteralExpr] then Some(binaryExpr.getLeft)
      else None

    candidateExpressionOpt.flatMap { candidateExpression =>
      memo.provenanceOf(candidateExpression) match
        case proven: NullProvenance.ProvenNonNull =>
          Some(
            AnnotationOwnedValidationMatch(
              binaryExpr,
              proven.originLabels.mkString(", "),
              proven.originLabels.mkString("|"),
              Set(AnnotationOwnedValidationKind.NullCheck)
            )
          )
        case NullProvenance.NotProven =>
          None
    }

  private def directMethodValidationMatch(
    methodCallExpr: MethodCallExpr
  ): Option[AnnotationOwnedValidationMatch] =
    blankCheckExpression(methodCallExpr)
      .flatMap(expression =>
        resolvedAnnotatedFieldContract(expression)
          .filter(_.isRequestOwned)
          .filter(_.supports(AnnotationOwnedValidationKind.BlankCheck))
          .map(contract => contractValidationMatch(methodCallExpr, contract, Set(AnnotationOwnedValidationKind.BlankCheck)))
      )
      .orElse(
        emptyCheckExpression(methodCallExpr)
          .flatMap(expression =>
            resolvedAnnotatedFieldContract(expression)
              .filter(_.isRequestOwned)
              .filter(_.supports(AnnotationOwnedValidationKind.EmptyCheck))
              .map(contract => contractValidationMatch(methodCallExpr, contract, Set(AnnotationOwnedValidationKind.EmptyCheck)))
          )
      )

  private def contractValidationMatch(
    lineNode: Node,
    contract: AnnotatedFieldContract,
    kinds: Set[AnnotationOwnedValidationKind]
  ): AnnotationOwnedValidationMatch =
    AnnotationOwnedValidationMatch(
      lineNode = lineNode,
      ownerLabel = contract.ownerSummary,
      dedupKey = s"${contract.ownerQualifiedName}.${contract.fieldName}",
      kinds = kinds
    )

  private def optionalValidationMatch(methodCallExpr: MethodCallExpr): Option[AnnotationOwnedValidationMatch] =
    Option.when(methodCallExpr.getNameAsString == "orElseThrow") {
      val chain = methodCallScopeChain(methodCallExpr)
      val ofNullableCallOpt = chain.find(_.getNameAsString == "ofNullable")
      val fieldFromOfNullableOpt = ofNullableCallOpt.flatMap(ofNullableValidatedField)
      val mappedFieldOpt = chain.find(_.getNameAsString == "map").flatMap(mappedOptionalField)
      val filterKinds = chain.filter(_.getNameAsString == "filter").flatMap(optionalFilterKinds).toSet
      val nullCheckKinds = fieldFromOfNullableOpt.toSeq
        .filter(fieldFromOfNullable =>
          mappedFieldOpt.forall(mappedField =>
            mappedField.ownerQualifiedName == fieldFromOfNullable.ownerQualifiedName &&
            mappedField.fieldName == fieldFromOfNullable.fieldName
          )
        )
        .filter(_.supports(AnnotationOwnedValidationKind.NullCheck))
        .map(_ => AnnotationOwnedValidationKind.NullCheck)
        .toSet
      val valueFieldOpt = mappedFieldOpt.orElse(fieldFromOfNullableOpt)
      val redundantFilterKinds = valueFieldOpt.toSeq.flatMap { contract =>
        filterKinds.filter(contract.supports)
      }.toSet
      val allKinds = nullCheckKinds ++ redundantFilterKinds

      valueFieldOpt
        .filter(_ => allKinds.nonEmpty)
        .map(contract => contractValidationMatch(methodCallExpr, contract, allKinds))
    }.flatten

  private def methodCallScopeChain(methodCallExpr: MethodCallExpr): Seq[MethodCallExpr] =
    Iterator
      .iterate(Option(methodCallExpr))(
        _.flatMap(_.getScope.toScala.collect { case scopeMethodCall: MethodCallExpr => scopeMethodCall })
      )
      .takeWhile(_.nonEmpty)
      .flatten
      .toSeq

  private def ofNullableValidatedField(methodCallExpr: MethodCallExpr): Option[AnnotatedFieldContract] =
    Option.when(
      methodCallExpr.getNameAsString == "ofNullable" &&
      methodCallExpr.getArguments.size() == 1
    )(methodCallExpr.getArgument(0)).flatMap(resolvedAnnotatedFieldContract).filter(_.isRequestOwned)

  private def mappedOptionalField(methodCallExpr: MethodCallExpr): Option[AnnotatedFieldContract] =
    Option.when(
      methodCallExpr.getNameAsString == "map" &&
      methodCallExpr.getArguments.size() == 1
    )(methodCallExpr.getArgument(0)).flatMap(mapLambdaFieldExpression).flatMap(resolvedAnnotatedFieldContract).filter(_.isRequestOwned)

  private def mapLambdaFieldExpression(expression: Expression): Option[Expression] =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr =>
        lambdaBodyExpression(lambdaExpr)
      case _ =>
        None

  private def lambdaBodyExpression(lambdaExpr: LambdaExpr): Option[Expression] =
    lambdaExpr.getBody match
      case expressionStmt: ExpressionStmt =>
        Some(expressionStmt.getExpression)
      case blockStmt: BlockStmt =>
        blockStmt.getStatements.asScala.toSeq.collectFirst {
          case returnStmt: ReturnStmt => returnStmt.getExpression.toScala
        }.flatten
      case _ =>
        None

  private def optionalFilterKinds(methodCallExpr: MethodCallExpr): Set[AnnotationOwnedValidationKind] =
    Option.when(
      methodCallExpr.getNameAsString == "filter" &&
      methodCallExpr.getArguments.size() == 1
    )(methodCallExpr.getArgument(0))
      .flatMap(mapLambdaFieldExpression)
      .map(filterValidationKinds)
      .getOrElse(Set.empty)

  private def filterValidationKinds(expression: Expression): Set[AnnotationOwnedValidationKind] =
    unwrapExpression(expression) match
      case unaryExpr: UnaryExpr if unaryExpr.getOperator == UnaryExpr.Operator.LOGICAL_COMPLEMENT =>
        filterValidationKinds(unaryExpr.getExpression)
      case methodCallExpr: MethodCallExpr =>
        Set(blankCheckExpression(methodCallExpr).map(_ => AnnotationOwnedValidationKind.BlankCheck),
          emptyCheckExpression(methodCallExpr).map(_ => AnnotationOwnedValidationKind.EmptyCheck)).flatten
      case binaryExpr: BinaryExpr if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(binaryExpr.getOperator) =>
        filterValidationKinds(binaryExpr.getLeft) ++ filterValidationKinds(binaryExpr.getRight)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.NOT_EQUALS =>
        Option.when(
          unwrapExpression(binaryExpr.getLeft).isInstanceOf[NullLiteralExpr] ||
          unwrapExpression(binaryExpr.getRight).isInstanceOf[NullLiteralExpr]
        )(Set(AnnotationOwnedValidationKind.NullCheck)).getOrElse(Set.empty)
      case _ =>
        Set.empty

  private def lambdaValidationMatches(lambdaExpr: LambdaExpr, memo: JavaLintSemanticMemo): Seq[AnnotationOwnedValidationMatch] =
    Option.when(lambdaOwningMethodName(lambdaExpr).exists(validationLambdaMethodNames.contains))(lambdaExpr).toSeq.flatMap { lambda =>
      lambda.getBody match
        case expressionStmt: ExpressionStmt =>
          collectDirectValidationMatches(expressionStmt.getExpression, memo)
        case blockStmt: BlockStmt =>
          val returnMatches = blockStmt.findAll(classOf[ReturnStmt]).asScala.toSeq.flatMap { returnStmt =>
            returnStmt.getExpression.toScala.toSeq.flatMap(collectDirectValidationMatches(_, memo))
          }
          val guardMatches = blockStmt.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
            Option.when(containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)) {
              collectDirectValidationMatches(ifStmt.getCondition, memo)
            }.getOrElse(Nil)
          }
          returnMatches ++ guardMatches
        case _ =>
          Nil
    }

  private def mergeAnnotationOwnedValidationMatches(
    matches: Seq[AnnotationOwnedValidationMatch]
  ): Seq[AnnotationOwnedValidationMatch] =
    matches
      .groupBy(matchResult => (lineOf(matchResult.lineNode), matchResult.dedupKey))
      .toSeq
      .sortBy(_._1)
      .flatMap { case (_, groupedMatches) =>
        groupedMatches.headOption.map { firstMatch =>
          firstMatch.copy(kinds = groupedMatches.flatMap(_.kinds).toSet)
        }
      }

  private def annotationOwnedValidationFinding(
    context: JavaLintContext,
    matchResult: AnnotationOwnedValidationMatch
  ): LintFinding =
    val orderedKinds = Seq(
      AnnotationOwnedValidationKind.NullCheck,
      AnnotationOwnedValidationKind.BlankCheck,
      AnnotationOwnedValidationKind.EmptyCheck
    ).filter(matchResult.kinds.contains)
    val checkSummary = orderedKinds.map {
      case AnnotationOwnedValidationKind.NullCheck => "null check"
      case AnnotationOwnedValidationKind.BlankCheck => "blank check"
      case AnnotationOwnedValidationKind.EmptyCheck => "empty check"
    }.mkString(" and ")
    val annotationSummary = orderedKinds.map {
      case AnnotationOwnedValidationKind.NullCheck => "@NotNull"
      case AnnotationOwnedValidationKind.BlankCheck => "@NotNull @NotBlank"
      case AnnotationOwnedValidationKind.EmptyCheck => "@Size(min = 1)"
    }.distinct.mkString(" and ")

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-annotation-owned-validation",
      message =
        s"$checkSummary on contract field '${matchResult.ownerLabel}' is redundant; $annotationSummary already covers that contract"
    )

  private def annotationContractViolatingAssignmentMatch(assignExpr: AssignExpr): Option[AnnotationContractViolatingAssignmentMatch] =
    Option.when(assignExpr.getOperator == AssignExpr.Operator.ASSIGN && !isInsideConstructor(assignExpr)) {
      for
        fieldContract <- resolvedAnnotatedFieldContract(assignExpr.getTarget)
        if fieldContract.isLiteralAssignmentOwned
        kind <- violatingAssignmentKind(fieldContract, assignExpr.getValue)
      yield AnnotationContractViolatingAssignmentMatch(assignExpr, fieldContract, kind)
    }.flatten

  private def violatingAssignmentKind(
    fieldContract: AnnotatedFieldContract,
    valueExpression: Expression
  ): Option[AnnotationContractViolationKind] =
    if fieldContract.hasNotNull && isNullLiteral(valueExpression) then
      Some(AnnotationContractViolationKind.NullAssignment)
    else if fieldContract.hasNotNull && fieldContract.hasNotBlank && isWhitespaceOnlyStringLiteral(valueExpression) then
      Some(AnnotationContractViolationKind.BlankLiteralAssignment)
    else if fieldContract.hasMinSize && isEmptyCollectionFactoryCall(valueExpression) then
      Some(AnnotationContractViolationKind.EmptyCollectionAssignment)
    else
      None

  private def annotationContractViolatingAssignmentFinding(
    context: JavaLintContext,
    matchResult: AnnotationContractViolatingAssignmentMatch
  ): LintFinding =
    val (assignmentSummary, annotationSummary) = matchResult.kind match
      case AnnotationContractViolationKind.NullAssignment =>
        "assignment of null" -> "@NotNull"
      case AnnotationContractViolationKind.BlankLiteralAssignment =>
        "blank string literal assignment" -> "@NotNull @NotBlank"
      case AnnotationContractViolationKind.EmptyCollectionAssignment =>
        "empty collection factory assignment" -> "@Size(min = 1)"

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-annotation-contract-violating-assignment",
      message =
        s"$assignmentSummary to annotated field '${matchResult.fieldContract.ownerSummary}' violates its $annotationSummary contract"
    )

  private def qualifiedSyntaxName(node: Node, writtenName: String): Option[String] =
    if writtenName.contains(".") then Some(writtenName)
    else
      node.findCompilationUnit().toScala.flatMap { unit =>
        val shadowed = unit.findAll(classOf[TypeDeclaration[?]]).asScala.exists(_.getNameAsString == writtenName)
        Option.unless(shadowed) {
          unit.getImports.asScala.filterNot(_.isAsterisk).map(_.getNameAsString)
            .find(_.endsWith(s".$writtenName"))
        }.flatten
      }

  private def frameworkAnnotation(annotation: AnnotationExpr, qualifiedName: String): Boolean =
    qualifiedSyntaxName(annotation, annotation.getNameAsString).contains(qualifiedName)

  private def schemaFields(owner: ClassOrInterfaceDeclaration): Seq[FieldDeclaration] =
    owner.getFields.asScala.toSeq.filterNot(_.isStatic)

  private def isKnownSchema(owner: ClassOrInterfaceDeclaration): Boolean =
    owner.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.mongo.Collection")) ||
      schemaFields(owner).exists(_.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.api.json.Property")))

  private def isInstantField(field: FieldDeclaration): Boolean =
    val temporalTypes = Set("java.time.Instant", "java.time.ZonedDateTime", "java.time.OffsetDateTime", "java.time.LocalDateTime")
    field.getElementType.isClassOrInterfaceType &&
      field.getElementType.asClassOrInterfaceType().getTypeArguments.isEmpty &&
      field.getVariables.asScala.forall(!_.getType.isArrayType) &&
      qualifiedSyntaxName(field, field.getElementType.asString).exists(temporalTypes.contains)

  private val deterministicSchemaStyleRule = JavaLintRule(
    id = "deterministic-schema-style",
    description = "Checks explicit schema names, scalar temporal schema fields and declaration layout",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations, JavaLintAstNeed.MethodDeclarations),
    scan = (context, fileIndex, _) =>
      val hits = mutable.ArrayBuffer.empty[LintFinding]
      def report(node: Node, invariant: String): Unit =
        hits += LintFinding(context.displayPath, lineOf(node), "deterministic-schema-style", invariant)
      def snake(name: String): Boolean = name.matches("[a-z][a-z0-9]*(?:_[a-z0-9]+)*")
      val unit = fileIndex.compilationUnit
      unit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.foreach { owner =>
        owner.getAnnotations.asScala.filter(frameworkAnnotation(_, "core.framework.mongo.Collection")).foreach { annotation =>
          annotationStringValue(annotation).filterNot(snake).foreach(_ => report(annotation, "Mongo collection name must be snake_case; plural meaning requires review"))
        }
        val ownedSchemaPath = !context.displayPath.contains("/client/") &&
          (context.displayPath.contains("/api/") || context.displayPath.contains("/ajax/") ||
            owner.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.mongo.Collection")))
        if ownedSchemaPath && isKnownSchema(owner) then
          val fields = schemaFields(owner)
          fields.foreach { field =>
            val temporal = isInstantField(field)
            if temporal then
              field.getVariables.asScala.filterNot(_.getNameAsString.endsWith("Time"))
                .foreach(variable => report(variable, "instant-bearing schema field must end with Time"))
              if fields.dropWhile(_ ne field).drop(1).exists(!isInstantField(_)) then
                report(field, "instant-bearing schema fields must form the final instance-field block")
            field.getAnnotations.asScala.foreach { annotation =>
              val property = frameworkAnnotation(annotation, "core.framework.api.json.Property")
              val mongoField = frameworkAnnotation(annotation, "core.framework.mongo.Field")
              if property || mongoField then
                annotationStringValue(annotation).foreach { name =>
                  if property && !snake(name) then report(annotation, "DTO @Property name must be snake_case")
                  if temporal && !name.endsWith("_time") then report(annotation, "instant-bearing serialized field name must end with _time")
                }
            }
          }
        owner.getFields.asScala.toSeq.sliding(2).foreach {
          case Seq(previous, next) if owner.getMembers.indexOf(next) == owner.getMembers.indexOf(previous) + 1 && previous.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.inject.Inject")) &&
              next.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.inject.Inject")) =>
            val between = for
              end <- previous.getEnd.toScala
              begin <- next.getBegin.toScala
            yield Files.readString(context.absolutePath).linesIterator.slice(end.line, begin.line - 1).exists(_.trim.isEmpty)
            if between.contains(true) then report(next, "consecutive @Inject fields must have no blank line between them")
          case _ => ()
        }
      }
      unit.findAll(classOf[EnumConstantDeclaration]).asScala.foreach { constant =>
        val annotations = constant.getAnnotations.asScala.toSeq
        val nameLine = constant.getTokenRange.toScala.toSeq.flatMap(_.iterator().asScala.toSeq)
          .find(token => token.getText == constant.getNameAsString).flatMap(_.getRange.toScala).map(_.begin.line)
        annotations.zipWithIndex.foreach { (annotation, index) =>
          val nextLine = annotations.lift(index + 1).flatMap(_.getBegin.toScala).map(_.line).orElse(nameLine)
          val endLine = annotation.getEnd.toScala.map(_.line)
          if endLine.zip(nextLine).exists((end, next) => next != end + 1) then
            report(annotation, "enum annotation must occupy its own line directly above the next annotation or constant")
        }
      }
      fileIndex.methodDeclarations.foreach { method =>
        method.getBody.toScala.foreach { body =>
          body.getBegin.toScala.foreach { begin =>
            val line = Files.readString(context.absolutePath).linesIterator.drop(begin.line - 1).nextOption().getOrElse("")
            if line.trim.matches("\\)\\s*\\{\\s*") then report(method, "method declaration must keep ) { on the last parameter line")
          }
        }
      }
      hits.toSeq
  )

  private val noSystemOutRule = JavaLintRule(
    id = "NO_SYSTEM_OUT",
    description = "Detects System.out/System.err usage",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("no-system-out"),
    scan = (context, fileIndex, _) =>
      fileIndex.methodCalls.collect {
        case call if Set("System.out.println", "System.err.println", "System.out.print", "System.err.print").contains(call.toString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "NO_SYSTEM_OUT",
            message = s"Use Logger instead of ${call.toString}"
          )
      }
  )

  private val thinServiceRelayRule = JavaLintRule(
    id = "shape-service-forbid-thin-service-relay",
    description = "Detects one-statement service wrappers that only rename-forward parameters to an injected dependency",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("THIN_SERVICE_RELAY", "thin_service_relay"),
    applicable = _.displayPath.endsWith("Service.java"),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap { method =>
        for
          serviceClass <- enclosingServiceClass(method).toSeq
          body <- methodBody(method).toSeq
          if body.getStatements.size() == 1
          call <- singleMethodCall(body.getStatement(0)).toSeq
          receiverName <- directReceiverName(call).toSeq
          if injectedDependencyFields(serviceClass).contains(receiverName)
          if simplePassThroughArguments(method, call)
        yield LintFinding(
          file = context.displayPath,
          line = lineOf(method),
          rule = "shape-service-forbid-thin-service-relay",
          message = s"method '${method.getNameAsString}' only renames parameters into '${receiverName}.${call.getNameAsString}(...)'. Decision question: does this method own boundary semantics (validation, refinement, transaction scope, error mapping, selection, aggregation) that justify the extra hop, or is it a middleman whose callers can reach the dependency directly? Keep the first, remove the second",
          severity = "warning"
        )
      }
  )

  private val noNarrativeClassJavadocRule = JavaLintRule(
    id = "no-narrative-class-javadoc",
    description = "Detects class Javadoc whose words only restate the class name",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("NO_NARRATIVE_CLASS_JAVADOC", "narrative_class_javadoc"),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDecl =>
        for
          comment <- classDecl.getJavadocComment.toScala.toSeq
          if narrativeJavadocRestates(comment.getContent, classDecl.getNameAsString)
        yield LintFinding(
          file = context.displayPath,
          line = lineOf(classDecl),
          rule = "no-narrative-class-javadoc",
          message = s"class Javadoc for '${classDecl.getNameAsString}' only restates its own name. Decision question: which invariant, ownership boundary, lifecycle or failure behaviour does a reader need that the name cannot carry? State that, or drop the comment",
          severity = "warning"
        )
      }
  )

  private val closedSetStringStateRule = JavaLintRule(
    id = "advisory-closed-set-string-state",
    description = "Detects a String value compared against a closed set of literals",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("CLOSED_SET_STRING_STATE", "closed_set_string_state"),
    scan = (context, fileIndex, _) =>
      literalComparisonTargets(fileIndex.compilationUnit).toSeq
        .filter { case (_, literals) => literals.size >= 3 }
        .sortBy(_._1)
        .map { case (name, literals) =>
          val sample = literals.toSeq.sorted.take(4).map(literal => s"\"$literal\"").mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fileIndex.compilationUnit),
            rule = "advisory-closed-set-string-state",
            message = s"'$name' is compared against ${literals.size} literal values ($sample). Decision question: is this set closed and owned here, so an enum would make the alternatives typed and exhaustive, or is it genuinely open/extensible external input whose contract belongs in documentation and validation?",
            severity = "warning"
          )
        }
  )

  private val trivialConverterWrapperRule = JavaLintRule(
    id = "shape-service-forbid-trivial-converter-wrapper",
    description = "Detects private converter wrapper helpers that only rename a direct Converter call",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("TRIVIAL_CONVERTER_WRAPPER", "trivial_converter_wrapper"),
    applicable = _.displayPath.endsWith("Service.java"),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap { method =>
        for
          _ <- enclosingServiceClass(method).toSeq
          if method.isPrivate
          body <- methodBody(method).toSeq
          if body.getStatements.size() == 1
          call <- singleMethodCall(body.getStatement(0)).toSeq
          receiverName <- directReceiverName(call).toSeq
          if receiverName.endsWith("Converter")
          if simplePassThroughArguments(method, call)
        yield LintFinding(
          file = context.displayPath,
          line = lineOf(method),
          rule = "shape-service-forbid-trivial-converter-wrapper",
          message = s"private helper '${method.getNameAsString}' only renames direct converter call '$receiverName.${call.getNameAsString}(...)'"
        )
      }
  )

  private val publicOrDomainNullReturnRule = JavaLintRule(
    id = "NO_PUBLIC_OR_DOMAIN_NULL_RETURN",
    description = "Flags `return null;` in public src/main methods and in domain code, except `*WebServiceImpl` classes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.ReturnStatements),
    aliases = Set("no-public-or-domain-null-return", "public_or_domain_null_return"),
    scan = (context, fileIndex, _) =>
      val isDomainPath = context.displayPath.contains("/domain/") || context.displayPath.contains("""\domain\""")
      val isMainPath = context.displayPath.contains("/src/main/") || context.displayPath.contains("""\src\main\""")

      fileIndex.returnStatements.collect {
        case returnStmt
            if returnStmt.getExpression.toScala.exists(_.isInstanceOf[NullLiteralExpr]) &&
               returnStmt.findAncestor(classOf[MethodDeclaration]).toScala.exists { method =>
                 val inWebServiceImpl = method
                   .findAncestor(classOf[ClassOrInterfaceDeclaration])
                   .toScala
                   .exists(_.getNameAsString.endsWith("WebServiceImpl"))
                 !inWebServiceImpl && ((isMainPath && method.isPublic) || isDomainPath)
               } =>
          val methodName = returnStmt.findAncestor(classOf[MethodDeclaration]).toScala.map(_.getNameAsString).getOrElse("<unknown>")
          LintFinding(
            file = context.displayPath,
            line = lineOf(returnStmt),
            rule = "NO_PUBLIC_OR_DOMAIN_NULL_RETURN",
            message = s"method '$methodName' returns null; prefer Optional, Either, or a real value contract (only classes named `*WebServiceImpl` are exempt)"
          )
      }
  )

  private val dtoApiFieldNoRawArrayRule = JavaLintRule(
    id = "dto-api-field-no-raw-array",
    description = "Flags raw array fields in DTO/API-facing contract classes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.fieldDeclarations.flatMap {
        case fieldDeclaration
            if fieldDeclaration.getVariables.asScala.exists(_.getType.isArrayType) &&
               enclosingDtoContractClass(fieldDeclaration).nonEmpty =>
          fieldDeclaration.getVariables.asScala.toSeq.filter(_.getType.isArrayType).map { variable =>
            LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-api-field-no-raw-array",
            message =
                s"DTO/API field '${variable.getNameAsString}' uses raw array type '${variable.getType}'; use List<T> or Set<T> for boundary contracts"
            )
          }
        case _ =>
          Nil
      }
  )

  private val noDtoRecordContractRule = JavaLintRule(
    id = "no-dto-record-contract",
    description = "Flags Java records in DTO/API-facing contract modules",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[RecordDeclaration]).asScala.toSeq.collect {
        case recordDeclaration if isDtoContractName(recordDeclaration.getNameAsString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(recordDeclaration),
            rule = "no-dto-record-contract",
            message =
              s"DTO/API contract '${recordDeclaration.getNameAsString}' is a record; use a POJO with public fields"
          )
      }
  )

  private val dtoRequestResponsePublicFieldsOnlyRule = JavaLintRule(
    id = "dto-request-response-public-fields-only",
    description = "Flags DTO/API contract private state and getter/setter methods",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations, JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val fieldFindings = fileIndex.fieldDeclarations.collect {
        case fieldDeclaration
            if !fieldDeclaration.isStatic &&
               !fieldDeclaration.isPublic &&
               enclosingDtoContractClass(fieldDeclaration).nonEmpty =>
          val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-request-response-public-fields-only",
            message =
              s"DTO/API contract field '$fieldNames' is not public; request/response/view DTOs use public fields"
          )
      }

      val accessorFindings = fileIndex.methodDeclarations.collect {
        case methodDeclaration
            if enclosingDtoContractClass(methodDeclaration).nonEmpty &&
               (
                 (methodDeclaration.getNameAsString.startsWith("get") && methodDeclaration.getParameters.isEmpty) ||
                 (methodDeclaration.getNameAsString.startsWith("is") && methodDeclaration.getParameters.isEmpty) ||
                 (methodDeclaration.getNameAsString.startsWith("set") && methodDeclaration.getParameters.size() == 1)
               ) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodDeclaration),
            rule = "dto-request-response-public-fields-only",
            message =
              s"DTO/API contract method '${methodDeclaration.getNameAsString}' looks like an accessor; use direct public field access"
          )
      }

      fieldFindings ++ accessorFindings
  )

  private val dtoNoInlineDefaultForOptionalObjectRule = JavaLintRule(
    id = "dto-no-inline-default-for-optional-object",
    description = "Flags inline defaults for optional non-container DTO/API object fields",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.fieldDeclarations.collect {
        case fieldDeclaration
            if !fieldDeclaration.isStatic &&
               !isNotNullAnnotated(fieldDeclaration) &&
               isNonContainerObjectType(fieldDeclaration.getElementType) &&
               enclosingDtoContractClass(fieldDeclaration).nonEmpty &&
               fieldDeclaration.getVariables.asScala.exists(_.getInitializer.isPresent) =>
          val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-no-inline-default-for-optional-object",
            message =
              s"optional DTO/API object field '$fieldNames' has an inline default; leave it null unless @NotNull requires a real value"
          )
      }
  )

  private val boBoundaryDtoSeparationRule = JavaLintRule(
    id = "bo-boundary-dto-separation",
    description = "Flags BO/non-BO webservice signatures that reuse the opposite boundary's request/response DTOs",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations
        .flatMap(boundaryDtoTypeMatches)
        .map(boundaryDtoTypeFinding(context, _))
  )

  private val webserviceExactlyOneHttpMethodRule = JavaLintRule(
    id = "webservice-exactly-one-http-method",
    description = "Flags WebService methods that do not have exactly one HTTP method annotation",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.collect {
        case methodDeclaration
            if isWebServiceMethod(methodDeclaration) &&
               httpMethodAnnotations(methodDeclaration).size != 1 =>
          val annotations = httpMethodAnnotations(methodDeclaration)
          val summary = if annotations.isEmpty then "none" else annotations.mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodDeclaration),
            rule = "webservice-exactly-one-http-method",
            message =
              s"WebService method '${methodDeclaration.getNameAsString}' has HTTP annotations [$summary]; declare exactly one of @GET/@POST/@PUT/@DELETE/@PATCH"
          )
      }
  )

  private val webserviceMethodRequiresPathRule = JavaLintRule(
    id = "webservice-method-requires-path",
    description = "Flags WebService methods without method-level @Path",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.collect {
        case methodDeclaration
            if isWebServiceMethod(methodDeclaration) &&
               !hasPathAnnotation(methodDeclaration) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodDeclaration),
            rule = "webservice-method-requires-path",
            message =
              s"WebService method '${methodDeclaration.getNameAsString}' is missing method-level @Path"
          )
      }
  )

  private val webservicePathParamMatchRule = JavaLintRule(
    id = "webservice-path-param-match",
    description = "Flags WebService @PathParam names that do not match method path variables",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap {
        case methodDeclaration if isWebServiceMethod(methodDeclaration) =>
          val pathValueOpt = methodDeclaration.getAnnotations.asScala.toSeq.flatMap(pathAnnotationValue).headOption
          pathValueOpt.toSeq.flatMap { pathValue =>
            val expectedNames = pathVariables(pathValue)
            val actualNames = methodDeclaration.getParameters.asScala.toSeq.flatMap(pathParamName).toSet
            val missingNames = expectedNames.diff(actualNames)
            val extraNames = actualNames.diff(expectedNames)

            Option.when(missingNames.nonEmpty || extraNames.nonEmpty) {
              val missingText = Option.when(missingNames.nonEmpty)(s"missing @PathParam for ${missingNames.toSeq.sorted.mkString(", ")}")
              val extraText = Option.when(extraNames.nonEmpty)(s"extra @PathParam ${extraNames.toSeq.sorted.mkString(", ")}")
              LintFinding(
                file = context.displayPath,
                line = lineOf(methodDeclaration),
                rule = "webservice-path-param-match",
                message =
                  s"WebService method '${methodDeclaration.getNameAsString}' path '$pathValue' has mismatched params: ${(missingText ++ extraText).mkString("; ")}"
              )
            }
          }
        case _ =>
          Nil
      }
  )

  private val webserviceSingleRequestBeanRule = JavaLintRule(
    id = "webservice-single-request-bean",
    description = "Flags WebService methods with more than one request bean parameter",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.collect {
        case methodDeclaration
            if isWebServiceMethod(methodDeclaration) &&
               requestBeanParameters(methodDeclaration).size > 1 =>
          val parameterNames = requestBeanParameters(methodDeclaration).map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodDeclaration),
            rule = "webservice-single-request-bean",
            message =
              s"WebService method '${methodDeclaration.getNameAsString}' has multiple request bean parameters: $parameterNames"
          )
      }
  )

  private val webserviceQueryParamBeanShapeRule = JavaLintRule(
    id = "webservice-query-param-bean-shape",
    description = "Flags GET/DELETE request beans that do not use flat @QueryParam fields",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap {
        case methodDeclaration
            if isWebServiceMethod(methodDeclaration) &&
               httpMethodAnnotations(methodDeclaration).exists(Set("GET", "DELETE").contains) =>
          requestBeanParameters(methodDeclaration).flatMap { parameter =>
            resolvedClassDeclaration(parameter, fileIndex).toSeq.flatMap { requestClass =>
              nonStaticFields(requestClass).flatMap { fieldDeclaration =>
                val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
                val missingQueryParamFinding = Option.when(!hasAnnotation(fieldDeclaration, "QueryParam")) {
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(fieldDeclaration),
                    rule = "webservice-query-param-bean-shape",
                    message =
                      s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' must use @QueryParam"
                  )
                }
                val propertyFinding = Option.when(hasAnnotation(fieldDeclaration, "Property")) {
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(fieldDeclaration),
                    rule = "webservice-query-param-bean-shape",
                    message =
                      s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' uses @Property; query-param beans use @QueryParam"
                  )
                }
                val complexTypeFinding = Option.when(isComplexQueryParamType(fieldDeclaration.getElementType)) {
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(fieldDeclaration),
                    rule = "webservice-query-param-bean-shape",
                    message =
                      s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' has complex type '${fieldDeclaration.getElementType}'; query-param beans must stay flat value fields"
                  )
                }

                Seq(missingQueryParamFinding, propertyFinding, complexTypeFinding).flatten
              }
            }
          }
        case _ =>
          Nil
      }
  )

  private val dtoFieldRequiresPropertyOrQueryParamRule = JavaLintRule(
    id = "dto-field-requires-property-or-queryparam",
    description = "Flags DTO/API public fields without @Property or @QueryParam",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.fieldDeclarations.collect {
        case fieldDeclaration
            if fieldDeclaration.isPublic &&
               !fieldDeclaration.isStatic &&
               enclosingDtoContractClass(fieldDeclaration).nonEmpty &&
               !hasSerializedContractAnnotation(fieldDeclaration) =>
          val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-field-requires-property-or-queryparam",
            message =
              s"DTO/API contract field '$fieldNames' is missing @Property or @QueryParam"
          )
      }
  )

  private val dtoEnumValueRequiresPropertyRule = JavaLintRule(
    id = "dto-enum-value-requires-property",
    description = "Flags API-facing enum constants without @Property",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq
        .filter(enumDeclaration =>
          enumDeclaration.getNameAsString.endsWith("View") ||
          enumDeclaration.getEntries.asScala.exists(hasAnnotation(_, "Property"))
        )
        .flatMap { enumDeclaration =>
          enumDeclaration.getEntries.asScala.toSeq.collect {
            case enumConstant if !hasAnnotation(enumConstant, "Property") =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(enumConstant),
                rule = "dto-enum-value-requires-property",
                message =
                  s"API enum '${enumDeclaration.getNameAsString}.${enumConstant.getNameAsString}' is missing @Property(name = \"...\")"
              )
          }
        }
  )

  private val dtoNoDuplicatePropertyNameRule = JavaLintRule(
    id = "dto-no-duplicate-property-name",
    description = "Flags duplicate serialized @Property/@QueryParam names in DTO/API beans and enums",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = context => isApiContractPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val fieldNames = fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq
        .filter(isDtoContractClassOrNestedBean)
        .flatMap(owner => owner.getFields.asScala.toSeq.flatMap(serializedNamesFromField(_, owner.getNameAsString)))

      val enumNames = fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq
        .flatMap(enumDeclaration =>
          enumDeclaration.getEntries.asScala.toSeq.flatMap(serializedNamesFromEnumConstant(_, enumDeclaration.getNameAsString))
        )

      (fieldNames ++ enumNames)
        .groupBy(name => (name.ownerName, name.annotationName, name.serializedName))
        .values
        .flatMap { duplicates =>
          Option.when(duplicates.size > 1) {
            val first = duplicates.minBy(lineOfName => lineOf(lineOfName.lineNode))
            val javaNames = duplicates.map(_.javaName).sorted.mkString(", ")
            LintFinding(
              file = context.displayPath,
              line = lineOf(first.lineNode),
              rule = "dto-no-duplicate-property-name",
              message =
                s"${first.ownerName} has duplicate @${first.annotationName} name '${first.serializedName}' on: $javaNames"
            )
          }
        }
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val dbPrimaryKeyNoNotNullRule = JavaLintRule(
    id = "db-primary-key-no-not-null",
    description = "Flags @PrimaryKey fields that also carry @NotNull",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = context => isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/"),
    scan = (context, fileIndex, _) =>
      fileIndex.fieldDeclarations.collect {
        case fieldDeclaration
            if hasAnnotation(fieldDeclaration, "PrimaryKey") &&
               hasAnnotation(fieldDeclaration, "NotNull") =>
          val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "db-primary-key-no-not-null",
            message =
              s"database primary key field '$fieldNames' must not declare @NotNull; core-ng treats primary keys separately"
          )
      }
  )

  private val cacheLoaderNoNullRule = JavaLintRule(
    id = "cache-loader-no-null",
    description = "Flags Cache.get loaders that return null",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls, JavaLintAstNeed.FieldDeclarations),
    applicable = context => isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/"),
    scan = (context, fileIndex, _) =>
      fileIndex.methodCalls.collect {
        case methodCallExpr
            if isCacheGetCall(methodCallExpr, fileIndex) &&
               methodCallExpr.getArgument(1).isInstanceOf[LambdaExpr] &&
               lambdaReturnsNull(methodCallExpr.getArgument(1).asInstanceOf[LambdaExpr]) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodCallExpr),
            rule = "cache-loader-no-null",
            message = "Cache.get loader returns null; core-ng cache loaders must return a real value or let failure propagate"
          )
      }
  )

  private val annotationOwnedValidationRule = JavaLintRule(
    id = "no-annotation-owned-validation",
    description = "Flags service/web re-validation of request DTO fields already owned by annotations",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    aliases = Set(
      "NO_ANNOTATION_OWNED_VALIDATION",
      "annotation_owned_validation",
      "nested-annotation-owned-validation",
      "nested_annotation_owned_validation"
    ),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { memo =>
        val directMatches = fileIndex.methodDeclarations.flatMap { method =>
          methodBody(method).toSeq.flatMap { body =>
            body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
              Option.when(containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)) {
                collectDirectValidationMatches(ifStmt.getCondition, memo)
              }.getOrElse(Nil)
            }
          }
        }
        val lambdaMatches = fileIndex.compilationUnit.findAll(classOf[LambdaExpr]).asScala.toSeq.flatMap(lambdaValidationMatches(_, memo))
        val optionalMatches = fileIndex.methodCalls.flatMap(optionalValidationMatch)

        mergeAnnotationOwnedValidationMatches(directMatches ++ lambdaMatches ++ optionalMatches)
          .map(annotationOwnedValidationFinding(context, _))
      }
  )

  private val annotationContractViolatingAssignmentRule = JavaLintRule(
    id = "no-annotation-contract-violating-assignment",
    description = "Flags obvious literal assignments that violate annotated DTO/domain/entity field contracts",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.Assignments),
    applicable = context => isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/"),
    scan = (context, fileIndex, _) =>
      fileIndex.assignmentExpressions
        .flatMap(annotationContractViolatingAssignmentMatch)
        .map(annotationContractViolatingAssignmentFinding(context, _))
  )

  private val fullyQualifiedNamesRule = JavaLintRule(
    id = "no-fully-qualified-names-in-code",
    description = "Flags fully-qualified type and static owner usage in Java code nodes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = context => isProductionJavaOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val typeFindings = fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceType]).asScala.toSeq.collect {
        case classOrInterfaceType
            if classOrInterfaceType.getScope.isPresent &&
               !isMethodReferenceScopeType(classOrInterfaceType) &&
               looksLikeFullyQualifiedTypeOwnerText(classOrInterfaceType.getNameWithScope) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(classOrInterfaceType),
            rule = "no-fully-qualified-names-in-code",
            message = s"use imports instead of fully-qualified type '${classOrInterfaceType.getNameWithScope}'"
          )
      }

      val methodOwnerFindings = fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
        case methodCallExpr
            if methodCallExpr.getScope.toScala.exists(scope => looksLikeFullyQualifiedTypeOwnerText(scope.toString)) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodCallExpr),
            rule = "no-fully-qualified-names-in-code",
            message =
              s"use imports instead of fully-qualified owner '${methodCallExpr.getScope.get}' in '${methodCallExpr.getNameAsString}(...)'"
          )
      }

      val methodReferenceFindings = fileIndex.compilationUnit.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.collect {
        case methodReferenceExpr
            if looksLikeFullyQualifiedTypeOwnerText(methodReferenceExpr.getScope.toString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodReferenceExpr),
            rule = "no-fully-qualified-names-in-code",
            message =
              s"use imports instead of fully-qualified owner '${methodReferenceExpr.getScope}' in method reference"
          )
      }

      val fieldAccessFindings = fileIndex.compilationUnit.findAll(classOf[FieldAccessExpr]).asScala.toSeq.collect {
        case fieldAccessExpr
            if !isMethodScope(fieldAccessExpr) &&
               fieldAccessExpr.getParentNode.toScala.forall(!_.isInstanceOf[FieldAccessExpr]) &&
               looksLikeFullyQualifiedMemberAccessText(fieldAccessExpr.toString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldAccessExpr),
            rule = "no-fully-qualified-names-in-code",
            message = s"use imports instead of fully-qualified member access '${fieldAccessExpr}'"
          )
      }

      (typeFindings ++ methodOwnerFindings ++ methodReferenceFindings ++ fieldAccessFindings)
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val containerTypePostfixNamingRule = JavaLintRule(
    id = "container-type-postfix-naming",
    description = "Flags Optional/Map/collection locals and private fields whose names do not reflect container shape",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    applicable = context => isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/"),
    scan = (context, fileIndex, _) =>
      val privateFieldMatches = fileIndex.compilationUnit.findAll(classOf[FieldDeclaration]).asScala.toSeq.flatMap { fieldDeclaration =>
        Option.when(fieldDeclaration.isPrivate) {
          fieldDeclaration.getVariables.asScala.toSeq.flatMap(variable => containerNamingMatch(variable, "private field"))
        }.getOrElse(Nil)
      }

      val localVariableMatches = fileIndex.compilationUnit.findAll(classOf[VariableDeclarationExpr]).asScala.toSeq.flatMap { variableDeclarationExpr =>
        variableDeclarationExpr.getVariables.asScala.toSeq.flatMap(variable => containerNamingMatch(variable, "local variable"))
      }

      (privateFieldMatches ++ localVariableMatches).map(containerNamingFinding(context, _))
  )

  private val dtoPluralListOperationDriftRule = JavaLintRule(
    id = "no-dto-plural-list-operation-drift",
    description = "Flags new interface list contracts that pluralize the resource noun",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isInterfaceDtoPath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val methodFindings = fileIndex.methodDeclarations.flatMap { methodDeclaration =>
        singlePluralListMethodResource(methodDeclaration.getNameAsString).map { resource =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodDeclaration),
            rule = "no-dto-plural-list-operation-drift",
            message =
              s"method '${methodDeclaration.getNameAsString}' pluralizes list resource '$resource'; prefer list + singular noun"
          )
        }
      }

      val classFindings = fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDeclaration =>
        singlePluralListDtoResource(classDeclaration.getNameAsString).map { resource =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(classDeclaration),
            rule = "no-dto-plural-list-operation-drift",
            message =
              s"class '${classDeclaration.getNameAsString}' pluralizes list resource '$resource'; prefer List + singular resource noun"
          )
        }
      }

      val pathFindings = fileIndex.compilationUnit.findAll(classOf[AnnotationExpr]).asScala.toSeq.flatMap { annotationExpr =>
        pathAnnotationValue(annotationExpr).flatMap { pathValue =>
          pluralizedListPathResource(pathValue).map { resource =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(annotationExpr),
              rule = "no-dto-plural-list-operation-drift",
              message = s"path '$pathValue' pluralizes list resource '$resource'; prefer singular resource segment before '/list'"
            )
          }
        }
      }

      methodFindings ++ classFindings ++ pathFindings
  )

  private val transactionCommitRequiredRule = JavaLintRule(
    id = "transaction-commit-required",
    description = "Flags try-with-resources transactions from beginTransaction() that never commit",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = context => isProductionJavaOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[TryStmt]).asScala.toSeq.flatMap { tryStmt =>
        transactionVariables(tryStmt).collect {
          case transactionVariable if !hasCommitCall(tryStmt, transactionVariable.getNameAsString) =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(transactionVariable),
              rule = "transaction-commit-required",
              message =
                s"transaction resource '${transactionVariable.getNameAsString}' from beginTransaction() is missing ${transactionVariable.getNameAsString}.commit() in the try body"
            )
        }
      }
  )

  private val sqlNoWildcardSelectRule = JavaLintRule(
    id = "sql-no-wildcard-select",
    description = "Flags SELECT * inside SQL passed to Database/Repository call sites",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
        case sqlCallExtraction if containsWildcardSelect(sqlCallExtraction.sqlAnalysis.sqlText) =>
          sqlConstructionFinding(
            context,
            sqlCallExtraction.call,
            "sql-no-wildcard-select",
            "SQL in Database/Repository call uses SELECT *; prefer an explicit projection"
          )
      }
  )

  private val sqlNoSingleQuoteSqlRule = JavaLintRule(
    id = "sql-no-single-quote-sql",
    description = "Flags single quotes inside Java-owned SQL passed to Database/Repository call sites",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val sqlCallFindings = fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
        case sqlCallExtraction if containsSingleQuote(sqlCallExtraction.sqlAnalysis.sqlText) =>
          sqlConstructionFinding(
            context,
            sqlCallExtraction.call,
            "sql-no-single-quote-sql",
            "SQL in Database/Repository call contains single quotes; prefer placeholders or typed DB params instead of quoted literals"
          )
      }

      val sqlConstructionFindings = fileIndex.methodDeclarations.flatMap(sqlConstructionAnalyses).collect {
        case (lineNode, sqlAnalysis) if containsSingleQuote(sqlAnalysis.sqlText) =>
          sqlConstructionFinding(
            context,
            lineNode,
            "sql-no-single-quote-sql",
            "SQL in Java-owned SQL construction contains single quotes; prefer placeholders or typed DB params instead of quoted literals"
          )
      }

      (sqlCallFindings ++ sqlConstructionFindings)
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val sqlPreferDbStringUtilPlaceholderTextRule = JavaLintRule(
    id = "sql-prefer-dbstringutil-placeholder-text",
    description = "Flags hand-built IN-clause placeholder or quoted-literal text in SQL assembly",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
        case sqlCallExtraction if sqlCallExtraction.sqlAnalysis.hasManualPlaceholderText =>
          sqlConstructionFinding(
            context,
            sqlCallExtraction.call,
            "sql-prefer-dbstringutil-placeholder-text",
            "SQL assembles IN-clause placeholder text manually; prefer DBStringUtil.placeHolderText(values) and bind the values as DB params"
          )
      }
  )

  private val sqlPreferRepositoryPartialUpdateRule = JavaLintRule(
    id = "sql-prefer-repository-partial-update",
    description = "Flags simple database.execute UPDATE statements that should use Repository.partialUpdate",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
        case sqlCallExtraction
            if isDatabaseExecuteCall(sqlCallExtraction.call) &&
               isSimpleRepositoryPartialUpdateCandidate(sqlCallExtraction.sqlAnalysis.sqlText) =>
          sqlConstructionFinding(
            context,
            sqlCallExtraction.call,
            "sql-prefer-repository-partial-update",
            "simple repo-backed partial update uses database.execute(\"UPDATE ...\"); prefer Repository.partialUpdate(...) for readability and field-write traceability"
          )
      }
  )

  private val sqlPreferDbStringUtilTableNameRule = JavaLintRule(
    id = "sql-prefer-dbstringutil-table-name",
    description = "Flags SQL construction that uses Entity.class.getAnnotation(Table.class).name() directly",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val sqlFormatFindings = fileIndex.methodDeclarations.flatMap { method =>
        val methodContext = methodSqlContext(method)
        methodBody(method).toSeq.flatMap { body =>
          body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
            case methodCallExpr
                if isStringsFormatCall(methodCallExpr) &&
                   looksLikeSql(sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr)).sqlText) &&
                   methodCallExpr.getArguments.asScala.toSeq.drop(1).exists(argument =>
                     sqlStringAnalysis(argument, methodContext, lineOf(methodCallExpr)).hasTableNameReflection
                   ) =>
              sqlConstructionFinding(
                context,
                methodCallExpr,
                "sql-prefer-dbstringutil-table-name",
                "SQL construction uses Entity.class.getAnnotation(Table.class).name(); prefer DBStringUtil.tableName(Entity.class)"
              )
          }
        }
      }

      val sqlCallFindings = fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
        case sqlCallExtraction if sqlCallExtraction.sqlAnalysis.hasTableNameReflection =>
          sqlConstructionFinding(
            context,
            sqlCallExtraction.call,
            "sql-prefer-dbstringutil-table-name",
            "SQL construction uses Entity.class.getAnnotation(Table.class).name(); prefer DBStringUtil.tableName(Entity.class)"
          )
      }

      (sqlFormatFindings ++ sqlCallFindings)
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val preferEnumConverterNullableSameNameRule = JavaLintRule(
    id = "prefer-enumconverter-nullable-same-name",
    description = "Flags nullable same-name enum conversions that can use EnumConverter.valueOfNullable",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val findings = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(enumConverterConditionalMatch)
          val ifMatches = body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap(enumConverterIfGuardMatch)
          val optionalMatches = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(enumConverterOptionalMatch)
          (conditionalMatches ++ ifMatches ++ optionalMatches).map(enumConverterFinding(context, _))
        }
      }

      findings
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val noRedundantEnumConverterNullCheckRule = JavaLintRule(
    id = "no-redundant-enumconverter-null-check",
    description = "Flags outer null checks around EnumConverter.valueOfNullable",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val findings = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val ifMatches = body.findAll(classOf[IfStmt]).asScala.toSeq
            .flatMap(redundantEnumConverterNullGuardMatch)
          val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq
            .flatMap(redundantEnumConverterNullGuardMatch)
          (ifMatches ++ conditionalMatches).map(redundantEnumConverterNullGuardFinding(context, _))
        }
      }

      findings
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val noEnumConverterNullableForNotNullRule = JavaLintRule(
    id = "no-enumconverter-nullable-for-notnull",
    description = "Flags EnumConverter.valueOfNullable on values proven non-null from trusted @NotNull provenance",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { memo =>
        fileIndex.methodCalls
          .flatMap(notNullEnumConverterNullableMatch(_, memo))
          .map(notNullEnumConverterNullableFinding(context, _))
      }
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val preferSameNameEnumConversionRule = JavaLintRule(
    id = "prefer-same-name-enum-conversion",
    description = "Flags exhaustive same-name enum identity switches reducible to direct same-name conversion",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      fileIndex.methodDeclarations
        .flatMap { method =>
          methodBody(method).toSeq.flatMap { body =>
            val switchExprMatches = body.findAll(classOf[SwitchExpr]).asScala.toSeq.flatMap { switchExpr =>
              sameNameEnumSwitchMatch(switchExpr, switchExpr.getSelector, switchExpr.getEntries.asScala.toSeq)
            }
            val switchStmtMatches = body.findAll(classOf[SwitchStmt]).asScala.toSeq.flatMap { switchStmt =>
              sameNameEnumSwitchMatch(switchStmt, switchStmt.getSelector, switchStmt.getEntries.asScala.toSeq)
            }
            switchExprMatches ++ switchStmtMatches
          }
        }
        .map(matchResult => sameNameEnumConversionFinding(context, matchResult, semanticMemoOpt))
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private def sameNameEnumConversionFinding(
    context: JavaLintContext,
    matchResult: SameNameEnumSwitchMatch,
    semanticMemoOpt: Option[JavaLintSemanticMemo]
  ): LintFinding =
    val sourceSimple = matchResult.sourceTypeName.split('.').lastOption.getOrElse(matchResult.sourceTypeName)
    val targetSimple = matchResult.targetTypeName.split('.').lastOption.getOrElse(matchResult.targetTypeName)
    val selectorProven = semanticMemoOpt.exists(memo => provenNonNullOf(memo, matchResult.selector).isDefined)
    val recommendation =
      if selectorProven then
        s"the selector is proven non-null; use ${targetSimple}.valueOf(<selector>.name()) directly"
      else
        s"use ${targetSimple}.valueOf(<selector>.name()) for proven non-null sources or EnumConverter.valueOfNullable(<selector>, ${targetSimple}.class) for genuinely nullable sources"

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-same-name-enum-conversion",
      message = s"same-name enum identity switch $sourceSimple -> $targetSimple; $recommendation"
    )

  private val noRedundantNullabilityOnProvenNotNullRule = JavaLintRule(
    id = "no-redundant-nullability-on-proven-notnull",
    description = "Flags null-sensitive operations on values proven non-null from trusted @NotNull provenance",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { memo =>
        fileIndex.methodDeclarations.flatMap { method =>
          methodBody(method).toSeq.flatMap { body =>
            val binaryFindings = body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap { binaryExpr =>
              for
                checkedExpression <- nullSensitiveBinaryExpression(binaryExpr)
                if !ownedByAnnotationOwnedValidation(binaryExpr)
                proven <- provenNonNullOf(memo, checkedExpression)
              yield redundantNullabilityFinding(context, binaryExpr, checkedExpression, proven)
            }
            val callFindings = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { methodCallExpr =>
              for
                checkedExpression <- nullSensitiveCallArgument(methodCallExpr)
                proven <- provenNonNullOf(memo, checkedExpression)
              yield redundantNullabilityFinding(context, methodCallExpr, checkedExpression, proven)
            }
            binaryFindings ++ callFindings
          }
        }
      }
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private def redundantNullabilityFinding(
    context: JavaLintContext,
    lineNode: Node,
    checkedExpression: Expression,
    proven: NullProvenance.ProvenNonNull
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(lineNode),
      rule = "no-redundant-nullability-on-proven-notnull",
      message =
        s"redundant null handling: '$checkedExpression' is proven non-null from ${proven.originLabels.mkString("; ")}; " +
          "remove this null/default handling"
    )

  private val preferNullUtilsNullLiftRule = JavaLintRule(
    id = "prefer-nullutils-null-lift",
    description = "Flags nullable single-transform lifts that can use NullUtils.orElseNull",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val findings = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(nullLiftConditionalMatch)
          val optionalMatches = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(nullUtilsOptionalMatch)
          (conditionalMatches ++ optionalMatches).map(nullLiftFinding(context, _))
        }
      }

      findings
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val preferCollectionUtilNullEmptyCheckRule = JavaLintRule(
    id = "prefer-collectionutil-null-empty-check",
    description = "Flags standalone collection null/empty checks that can use CollectionUtil helpers",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val findings = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap { binaryExpr =>
            collectionNullEmptyBranches(binaryExpr)
              .flatMap { case (collectionExpression, preferMethod) =>
                resolvedExpressionTypeDescription(collectionExpression)
                  .filter(looksLikeCollectionTypeDescription)
                  .map(_ => CollectionNullEmptyMatch(binaryExpr, collectionExpression, preferMethod))
              }
              .map(collectionNullEmptyFinding(context, _))
          }
        }
      }

      findings
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val preferCollectionUtilSafeListRule = JavaLintRule(
    id = "prefer-collectionutil-safe-list",
    description = "Flags nullable list defaulting to List.of() that can use CollectionUtil.safeList",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val findings = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(safeListConditionalMatch)
          val optionalMatches = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(safeListOptionalMatch)
          (conditionalMatches ++ optionalMatches).flatMap { matchResult =>
            resolvedExpressionTypeDescription(matchResult.listExpression)
              .filter(looksLikeListTypeDescription)
              .map(_ => safeListFinding(context, matchResult))
          }
        }
      }

      findings
        .groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val adjacentStreamMapRule = JavaLintRule(
    id = "no-adjacent-stream-map",
    description = "Detects adjacent Stream.map stages, including helper-returned stream chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_ADJACENT_STREAM_MAP", "adjacent_stream_map"),
    scan = (context, _, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
        case analysis if analysis.isAdjacentMap =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "no-adjacent-stream-map",
            message = "Collapse adjacent Stream.map stages into one transform when the combined lambda stays readable"
          )
      })
  )

  private val adjacentStreamFilterRule = JavaLintRule(
    id = "no-adjacent-stream-filter",
    description = "Detects adjacent Stream.filter stages, including helper-returned stream chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_ADJACENT_STREAM_FILTER", "adjacent_stream_filter"),
    scan = (context, _, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
        case analysis if analysis.isAdjacentFilter =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "no-adjacent-stream-filter",
            message = "Collapse adjacent Stream.filter stages into one predicate when the merged condition stays readable"
          )
      })
  )

  private val multiStageStreamMapFilterRule = JavaLintRule(
    id = "no-multi-stage-stream-map-filter",
    description = "Detects three-or-more consecutive Stream map/filter stages, including mixed chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_MULTI_STAGE_STREAM_MAP_FILTER", "multi_stage_stream_map_filter"),
    scan = (context, _, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
        case analysis
            if isMapOrFilterCall(analysis.call) &&
               analysis.isOutermostMapOrFilter &&
               analysis.contiguousMapFilterStageCount >= 3 &&
               analysis.isStreamCall =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "no-multi-stage-stream-map-filter",
            message = "Collapse 3+ consecutive Stream map/filter stages into a simpler pipeline, even if that means a fatter lambda when readability stays reasonable"
          )
      })
  )

  private val collectorsToListRule = JavaLintRule(
    id = "NO_COLLECTORS_TO_LIST",
    description = "Flags collect(Collectors.toList()) on stream pipelines and prefers toList()",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("no-collectors-to-list", "collectors_to_list"),
    scan = (context, _, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
        case analysis if analysis.isCollectorsToListCollect =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "NO_COLLECTORS_TO_LIST",
            message = "Prefer Stream.toList() over collect(Collectors.toList())"
          )
      })
  )

  private val dtoForbidCrossDtoNestedTypeRule = JavaLintRule(
    id = "dto-forbid-cross-dto-nested-type",
    description = "Flags interface DTO fields typed as another DTO's nested static class",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    aliases = Set("DTO_FORBID_CROSS_DTO_NESTED_TYPE", "cross_dto_nested_type"),
    applicable = context => isInterfaceDtoPath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { semanticMemo =>
        fileIndex.fieldDeclarations.flatMap { field =>
          for
            currentTopLevelClass <- outermostEnclosingClass(field).toSeq
            nestedOwnerQualifiedName <- semanticMemo.crossDtoNestedOwnerQualifiedName(field).toSeq
            currentTopLevelQualifiedName = qualifiedClassName(fileIndex.packageName, currentTopLevelClass.getNameAsString)
            if nestedOwnerQualifiedName != currentTopLevelQualifiedName
          yield
            val fieldNames = field.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
            LintFinding(
              file = context.displayPath,
              line = lineOf(field),
              rule = "dto-forbid-cross-dto-nested-type",
              message =
                s"field '$fieldNames' uses nested type '${field.getElementType}' from '$nestedOwnerQualifiedName'; use a nested type on '${currentTopLevelClass.getNameAsString}' or promote the shared shape to a top-level *View"
            )
        }
      }
  )

  private def isNestableDtoClassCandidate(className: String, displayPath: String): Boolean =
    PlacementRepoIndex.isApiContractPath(displayPath) &&
      !className.endsWith("Request") &&
      !className.endsWith("Response") &&
      !className.endsWith("WebService") &&
      !className.endsWith("Message") &&
      !className.endsWith("Event") &&
      !className.endsWith("Client") &&
      !className.endsWith("Exception") &&
      !className.endsWith("App") &&
      !className.endsWith("Module") &&
      !className.endsWith("Config")

  private val topLevelTypeTwoConsumersRule = JavaLintRule(
    id = "top-level-type-two-consumers",
    description = "Flags top-level enum/record/DTO declarations with fewer than 2 consuming files",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("TOP_LEVEL_TYPE_TWO_CONSUMERS", "premature_top_level_type"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.getTypes.asScala.toSeq.flatMap {
        case enumDeclaration: EnumDeclaration =>
          consumerShortageFinding(context, enumDeclaration.getNameAsString, "enum", lineOf(enumDeclaration))
        case recordDeclaration: RecordDeclaration =>
          consumerShortageFinding(context, recordDeclaration.getNameAsString, "record", lineOf(recordDeclaration))
        case classDeclaration: ClassOrInterfaceDeclaration
          if !classDeclaration.isInterface && isNestableDtoClassCandidate(classDeclaration.getNameAsString, context.displayPath) =>
          consumerShortageFinding(context, classDeclaration.getNameAsString, "class", lineOf(classDeclaration))
        case _ =>
          Nil
      }
  )

  private def consumerShortageFinding(
    context: JavaLintContext,
    simpleName: String,
    kindKeyword: String,
    line: Int
  ): Seq[LintFinding] =
    val consumers = PlacementRepoIndex.load(context.root).consumerFileCount(simpleName, context.absolutePath)
    Option.when(consumers < 2)(
      LintFinding(
        file = context.displayPath,
        line = line,
        rule = "top-level-type-two-consumers",
        severity = "warning",
        message =
          s"top-level $kindKeyword '$simpleName' has $consumers consuming file(s) in the repo; nest it in its owning type, or land it together with the 2+ consumers that justify top-level placement"
      )
    ).toSeq

  private val duplicateNestedTypeAcrossFilesRule = JavaLintRule(
    id = "duplicate-nested-type-across-files",
    description = "Flags nested types whose normalized declaration is identical to a nested type in another file of the same layer",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("DUPLICATE_NESTED_TYPE_ACROSS_FILES", "nested_type_extraction"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, _, _) =>
      val index = PlacementRepoIndex.load(context.root)
      index.nestedDeclarationsIn(context.absolutePath).filter(_.meetsNoiseFloor).flatMap { declaration =>
        val duplicates = index.sameShapeNestedSites(
          declaration.simpleName,
          declaration.normalizedDeclaration,
          PlacementRepoIndex.comparisonScopeKey(context.displayPath),
          excludingPath = context.absolutePath
        )
        Option.when(duplicates.nonEmpty)(
          LintFinding(
            file = context.displayPath,
            line = declaration.line,
            rule = "duplicate-nested-type-across-files",
            message =
              duplicates.sortBy(_.absolutePath.toString).headOption.fold("")(duplicate =>
                s"nested type '${declaration.simpleName}' is identical to the nested type at ${context.root.relativize(duplicate.absolutePath)}; extract the shared shape to a top-level type (now with 2+ consumers)"
              )
          )
        ).toSeq
      }
  )

  private def isPlacementGatePath(displayPath: String): Boolean =
    displayPath.contains("/src/main/java/") || displayPath.startsWith("tools/fixtures/java-lint")

  private val rawJdkConcurrencyMethodNames = Set("supplyAsync", "runAsync", "parallelStream")
  private val rawJdkExecutorFactoryNames = Set(
    "newFixedThreadPool",
    "newCachedThreadPool",
    "newSingleThreadExecutor",
    "newScheduledThreadPool",
    "newWorkStealingPool",
    "newVirtualThreadPerTaskExecutor"
  )
  private val rawJdkConcurrencyTypeNames = Set("Thread", "ForkJoinPool", "ThreadPoolExecutor", "ScheduledThreadPoolExecutor")

  private val noRawJdkConcurrencyRule = JavaLintRule(
    id = "no-raw-jdk-concurrency",
    description = "Flags raw JDK concurrency primitives that bypass core-ng Executor and lose ScopedValue ActionLogContext",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("NO_RAW_JDK_CONCURRENCY", "raw_jdk_concurrency"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val methodFindings = fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
        val scopeText = call.getScope.toScala.map(_.toString).getOrElse("")
        val isRaw =
          rawJdkConcurrencyMethodNames.contains(call.getNameAsString) ||
            (rawJdkExecutorFactoryNames.contains(call.getNameAsString) && scopeText.endsWith("Executors")) ||
            (call.getNameAsString == "mapConcurrent" && scopeText.contains("Gatherers"))
        Option.when(isRaw)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "no-raw-jdk-concurrency",
            message =
              s"raw JDK concurrency '${call.getNameAsString}' runs outside core-ng's Executor and loses ScopedValue ActionLogContext (structured Kibana logs); inject core.framework.async.Executor and use executor.submit(...)"
          )
        ).toSeq
      }
      val creationFindings = fileIndex.compilationUnit.findAll(classOf[ObjectCreationExpr]).asScala.toSeq.flatMap { creation =>
        val simpleName = creation.getType.getNameAsString
        Option.when(rawJdkConcurrencyTypeNames.contains(simpleName))(
          LintFinding(
            file = context.displayPath,
            line = lineOf(creation),
            rule = "no-raw-jdk-concurrency",
            message =
              s"'new $simpleName' runs outside core-ng's Executor and loses ScopedValue ActionLogContext (structured Kibana logs); inject core.framework.async.Executor and use executor.submit(...)"
          )
        ).toSeq
      }
      methodFindings ++ creationFindings
  )

  private val loggerFieldShapeRule = JavaLintRule(
    id = "logger-field-shape",
    description = "Flags Logger fields that are static in non-static-namespace owners, misnamed, or initialized with a foreign class literal",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    aliases = Set("LOGGER_FIELD_SHAPE", "logger_shape"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.fieldDeclarations.flatMap { field =>
        field.getElementType match
          case classType: ClassOrInterfaceType if classType.getNameAsString == "Logger" =>
            val enclosingType = field.findAncestor(classOf[TypeDeclaration[?]]).toScala.collectFirst {
              case classDecl: ClassOrInterfaceDeclaration => classDecl
            }
            val staticAllowed = enclosingType.exists(ownerShapeOf(_, context) == OwnerShape.StaticNamespace)
            val expectedFieldName = if staticAllowed then "LOGGER" else "logger"
            val violations =
              (if !staticAllowed && field.getModifiers.asScala.exists(_.getKeyword == Modifier.Keyword.STATIC) then Seq("static") else Nil) ++
                field.getVariables.asScala.toSeq.filterNot(_.getNameAsString == expectedFieldName).map(variable => s"misnamed '${variable.getNameAsString}'") ++
                foreignLoggerClassLiteral(field).toSeq
            if violations.nonEmpty then
              val violationText = violations.mkString(", ")
              Seq(
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(field),
                  rule = "logger-field-shape",
                  message =
                    if staticAllowed then
                      s"logger field violates core-ng shape ($violationText); static-only namespace owners use 'private static final Logger LOGGER = LoggerFactory.getLogger(<EnclosingClass>.class)'"
                    else
                      s"logger field violates core-ng shape ($violationText); use 'private final Logger logger = LoggerFactory.getLogger(<EnclosingClass>.class)'"
                )
              )
            else Nil
          case _ => Nil
      }
  )

  private def foreignLoggerClassLiteral(field: FieldDeclaration): Option[String] =
    val enclosingName = field.findAncestor(classOf[TypeDeclaration[?]]).toScala.map(_.getNameAsString)
    field.getVariables.asScala.toSeq.flatMap(_.getInitializer.toScala).collectFirst {
      case call: MethodCallExpr if call.getNameAsString == "getLogger" && call.getArguments.size() == 1 =>
        call.getArgument(0) match
          case classExpr: ClassExpr =>
            classExpr.getType match
              case classType: ClassOrInterfaceType =>
                val ownerName = classType.getNameAsString
                enclosingName.filter(_ != ownerName).map(name => s"getLogger(${ownerName}.class) does not reference enclosing '$name'")
              case _ => None
          case _ => None
    }.flatten

  private enum OwnerShape:
    case ManagedOwner, StaticNamespace, Unclassified

  private val approvedStaticNamespacePostfixes = Set(
    "Parser",
    "Classifier",
    "Converter",
    "Mapper",
    "Factory",
    "Resolver",
    "Formatter",
    "Validator",
    "Normalizer",
    "Matcher",
    "Extractor",
    "Calculator",
    "Capturer",
    "Preparer",
    "Codec",
    "Helper",
    "Util",
    "Utils"
  )

  private def hasInjectAnnotatedField(typeDecl: ClassOrInterfaceDeclaration): Boolean =
    typeDecl.getFields.asScala.toSeq.exists(field =>
      field.getAnnotations.asScala.toSeq.exists(_.getNameAsString == "Inject"))

  private def isStaticOnlyNamespace(typeDecl: ClassOrInterfaceDeclaration): Boolean =
    !typeDecl.isInterface &&
      !typeDecl.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.ABSTRACT) &&
      typeDecl.getFields.asScala.toSeq.forall(field =>
        field.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC)) &&
      typeDecl.getMethods.asScala.toSeq.exists(method =>
        method.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC)) &&
      typeDecl.getMethods.asScala.toSeq.forall(method =>
        method.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC))

  private def ownerShapeOf(typeDecl: ClassOrInterfaceDeclaration, context: JavaLintContext): OwnerShape =
    if typeDecl.isInterface then OwnerShape.Unclassified
    else if hasInjectAnnotatedField(typeDecl) then OwnerShape.ManagedOwner
    else if PlacementRepoIndex.load(context.root).isBindTarget(typeDecl.getNameAsString, context.absolutePath) then
      OwnerShape.ManagedOwner
    else if isStaticOnlyNamespace(typeDecl) then OwnerShape.StaticNamespace
    else OwnerShape.Unclassified

  private def isServicePackageName(packageName: String): Boolean =
    packageName.split('.').contains("service")

  private def hasApprovedNamespacePostfix(name: String): Boolean =
    approvedStaticNamespacePostfixes.exists(name.endsWith)

  private val managedOwnerNoStaticMethodRule = JavaLintRule(
    id = "managed-owner-no-static-method",
    description =
      "Flags static methods declared by core-ng managed owners (classes with @Inject fields or explicit bind registration)",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("MANAGED_OWNER_NO_STATIC_METHOD", "managed_owner_no_static_method"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { typeDecl =>
        if typeDecl.isInterface || ownerShapeOf(typeDecl, context) != OwnerShape.ManagedOwner then Nil
        else
          typeDecl.getMethods.asScala.toSeq
            .filter(method => method.getModifiers.asScala.exists(_.getKeyword == Modifier.Keyword.STATIC))
            .map(method =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(method),
                rule = "managed-owner-no-static-method",
                message =
                  s"managed core-ng owner '${typeDecl.getNameAsString}' declares static method '${method.getNameAsString}'; managed application objects express behavior as instance methods - drop 'static', or move behavior that owns no managed state to a dedicated static-only namespace owner"
              )
            )
      }
  )

  private val serviceOwnerNamingGrammarRule = JavaLintRule(
    id = "service-owner-naming-grammar",
    description =
      "Under service/** packages: managed owners must end with Service; static-only namespaces must never end with Service and must use an approved semantic postfix",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("SERVICE_OWNER_NAMING_GRAMMAR", "service_owner_naming_grammar"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      if !isServicePackageName(fileIndex.packageName) then Nil
      else
        fileIndex.compilationUnit.getTypes.asScala.toSeq.collect {
          case classDecl: ClassOrInterfaceDeclaration if !classDecl.isInterface => classDecl
        }.flatMap { classDecl =>
          val name = classDecl.getNameAsString
          if name.endsWith("Exception") then Nil
          else
            ownerShapeOf(classDecl, context) match
              case OwnerShape.ManagedOwner if !name.endsWith("Service") =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"managed core-ng owner '$name' under a service package is proven managed by @Inject/bind evidence but does not end with 'Service'; under service/** the Service postfix is the ownership signal separating managed application objects from static namespaces"
                  )
                )
              case OwnerShape.StaticNamespace if name.endsWith("Service") =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package ends with 'Service'; the Service postfix is reserved for managed core-ng application objects, so the name misstates its ownership - rename with an approved semantic postfix (e.g. Parser, Converter, Helper)"
                  )
                )
              case OwnerShape.StaticNamespace if !hasApprovedNamespacePostfix(name) =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package lacks an approved semantic postfix; approved vocabulary: ${approvedStaticNamespacePostfixes.toSeq.sorted.mkString(", ")}"
                  )
                )
              case _ => Nil
        }
  )

  private val privateHelperLocalityRule = JavaLintRule(
    id = "private-helper-locality",
    description =
      "Flags exclusive private helpers separated from their owning entrypoint overload group by unrelated non-private methods",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("PRIVATE_HELPER_LOCALITY", "private_helper_locality"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { memo =>
        fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { typeDecl =>
          memo.privateHelperAnalysis(typeDecl).misplaced.map { misplaced =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(misplaced.helper),
              rule = "private-helper-locality",
              severity = "warning",
              message =
                s"private helper '${misplaced.helper.getNameAsString}' is called only by the '${misplaced.ownerGroup}' entrypoint group but unrelated method(s) ${misplaced.separators.map(separator => s"'${separator.getNameAsString}'").distinct.mkString(", ")} separate them; place exclusive helpers (and helpers they own, transitively) directly after the owning entrypoint cluster, and shared helpers in a shared private section below the exclusive clusters"
            )
          }
        }
      }
  )

  private val orphanPrivateHelperRule = JavaLintRule(
    id = "orphan-private-helper",
    description = "Flags private methods with no resolved callers in the declaring class (dead-code candidates)",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("ORPHAN_PRIVATE_HELPER", "orphan_private_helper"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, semanticMemoOpt) =>
      semanticMemoOpt.toSeq.flatMap { memo =>
        fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { typeDecl =>
          memo.privateHelperAnalysis(typeDecl).orphans.map { orphan =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(orphan),
              rule = "orphan-private-helper",
              severity = "warning",
              message =
                s"private method '${orphan.getNameAsString}' in '${typeDecl.getNameAsString}' has no resolved callers in this class; orphan private helpers are dead-code candidates - delete it, or wire it into an entrypoint if it still carries live behavior"
            )
          }
        }
      }
  )

  private val implementationMechanicsPackageSegments = Set(
    "builder",
    "calculator",
    "checker",
    "converter",
    "function",
    "helper",
    "inner",
    "static",
    "util",
    "utils",
    "validator"
  )

  private def isDirectlyUnderServiceRoot(packageName: String): Boolean =
    packageName.split('.').lastOption.contains("service")

  private def mechanicsBucketSegmentAfterService(packageName: String): Option[String] =
    packageName.split('.').sliding(2).collectFirst {
      case Array("service", segment) if implementationMechanicsPackageSegments.contains(segment) => segment
    }

  private val serviceCapabilityCohesionRule = JavaLintRule(
    id = "service-capability-cohesion",
    description =
      "Advisory: flags static-only namespaces and semantically shared models stranded directly under service/, and implementation-mechanics package buckets under service/, recommending a cohesive service/<capability>/ home without inventing the capability name",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("SERVICE_CAPABILITY_COHESION", "service_capability_cohesion"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      if !isServicePackageName(fileIndex.packageName) then Nil
      else if isDirectlyUnderServiceRoot(fileIndex.packageName) then
        fileIndex.compilationUnit.getTypes.asScala.toSeq.flatMap(typeDecl => serviceRootStrandFindings(context, typeDecl))
      else
        mechanicsBucketSegmentAfterService(fileIndex.packageName).toSeq.flatMap { bucket =>
          fileIndex.compilationUnit.getTypes.asScala.toSeq.map(typeDecl => mechanicsBucketFinding(context, typeDecl, bucket))
        }
  )

  private def serviceRootStrandFindings(context: JavaLintContext, typeDecl: TypeDeclaration[?]): Seq[LintFinding] =
    typeDecl match
      case classDecl: ClassOrInterfaceDeclaration if !classDecl.isInterface =>
        val name = classDecl.getNameAsString
        if name.endsWith("Exception") then Nil
        else
          ownerShapeOf(classDecl, context) match
            case OwnerShape.StaticNamespace =>
              Seq(
                capabilityCohesionFinding(
                  context,
                  lineOf(classDecl),
                  s"static-only namespace '$name' sits directly under the service root; capability collaborators belong in a cohesive service/<capability>/ package - reuse an existing business-capability vocabulary or identify the real one from neighboring collaborators, and leave this advisory unresolved when ownership is genuinely ambiguous instead of inventing a name"
                )
              )
            case OwnerShape.Unclassified =>
              sharedServiceRootModelFindings(context, name, lineOf(classDecl))
            case OwnerShape.ManagedOwner =>
              Nil
      case recordDecl: RecordDeclaration =>
        if PlacementRepoIndex.load(context.root).isBindTarget(recordDecl.getNameAsString, context.absolutePath) then Nil
        else sharedServiceRootModelFindings(context, recordDecl.getNameAsString, lineOf(recordDecl))
      case _ =>
        Nil

  private def sharedServiceRootModelFindings(context: JavaLintContext, name: String, line: Int): Seq[LintFinding] =
    val consumers = PlacementRepoIndex.load(context.root).moduleScopedConsumerFileCount(name, context.absolutePath)
    Option
      .when(consumers >= 2)(
        capabilityCohesionFinding(
          context,
          line,
          s"'$name' sits directly under the service root and is referenced by $consumers other production file(s) of this module; a genuinely shared capability model belongs with its cohesive business capability - service/<capability>/model for shared models, service/<capability>/ for collaborators - reuse an existing capability vocabulary or identify the real one, and leave this advisory unresolved when ownership is genuinely ambiguous instead of inventing a name"
        )
      )
      .toSeq

  private def mechanicsBucketFinding(
      context: JavaLintContext,
      typeDecl: TypeDeclaration[?],
      bucket: String
  ): LintFinding =
    capabilityCohesionFinding(
      context,
      lineOf(typeDecl),
      s"'${typeDecl.getNameAsString}' lives in the implementation-mechanics package 'service.$bucket'; mechanics buckets group code by Java implementation kind instead of business capability - move it into the cohesive service/<capability>/ package that owns this behavior, reusing an existing capability vocabulary or identifying the real one rather than deriving a package name from the class postfix"
    )

  private def capabilityCohesionFinding(context: JavaLintContext, line: Int, detail: String): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = line,
      rule = "service-capability-cohesion",
      severity = "warning",
      message = detail
    )

  private val preferCorengCollectionConstructorsRule = JavaLintRule(
    id = "prefer-coreng-collection-constructors",
    description = "Flags JDK collection constructors where core-ng Lists/Maps factory methods are prescribed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("PREFER_CORENG_COLLECTION_CONSTRUCTORS", "coreng_collections"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[ObjectCreationExpr]).asScala.toSeq.flatMap { creation =>
        val classType = creation.getType
        val replacement = (classType.getNameAsString, creation.getArguments.size()) match
          case ("ArrayList", 0) => Some("Lists.newArrayList()")
          case ("HashMap", 0) => Some("Maps.newHashMap()")
          case ("HashMap", 1) if isIntLiteralSized(creation) => Some("Maps.newHashMapWithExpectedSize(n)")
          case _ => None
        replacement.toSeq.map(replacementText =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(creation),
            rule = "prefer-coreng-collection-constructors",
            message = s"'new ${classType.getNameAsString}' bypasses core-ng collection utilities; use $replacementText instead"
          )
        )
      }
  )

  private def isIntLiteralSized(creation: ObjectCreationExpr): Boolean =
    creation.getArgument(0) match
      case _: IntegerLiteralExpr => true
      case unaryExpr: UnaryExpr =>
        unaryExpr.getExpression match
          case _: IntegerLiteralExpr => true
          case _ => false
      case _ => false

  private val preferStringsFormatRule = JavaLintRule(
    id = "prefer-strings-format",
    description = "Flags String.format where core-ng Strings.format (SLF4J-style {}) is prescribed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("PREFER_STRINGS_FORMAT", "strings_format"),
    applicable = context => isPlacementGatePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
        val scopeText = call.getScope.toScala.map(_.toString).getOrElse("")
        val firstArgIsLiteral = call.getArguments.size() > 0 && (call.getArgument(0) match
          case _: LiteralStringValueExpr => true
          case _ => false
        )
        Option.when(call.getNameAsString == "format" && scopeText == "String" && firstArgIsLiteral)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "prefer-strings-format",
            message = "String.format uses %-style placeholders; prefer core-ng Strings.format(\"... {} ...\", args) for SLF4J-style consistency"
          )
        ).toSeq
      }
  )

  private def isRequestParameterType(typeName: String): Boolean =
    val raw = rawTypeName(typeName)
    raw.endsWith("Request") || raw.endsWith("AJAXRequest")

  private def isRequestFieldAccess(expression: Expression, requestParamNames: Set[String]): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        unwrapExpression(fieldAccessExpr.getScope) match
          case nameExpr: NameExpr => requestParamNames.contains(nameExpr.getNameAsString)
          case _ => false
      case _ => false

  private def isNullUtilsDefaultCoalescingCall(call: MethodCallExpr, requestParamNames: Set[String]): Boolean =
    val isNullUtils = (call.getNameAsString == "orElse" || call.getNameAsString == "orElseGet") &&
      call.getScope.toScala.exists(s => s.toString == "NullUtils" || s.toString.endsWith(".NullUtils"))

    isNullUtils && {
      if call.getArguments.size() >= 2 && isRequestFieldAccess(call.getArgument(0), requestParamNames) then
        true
      else if call.getArguments.size() >= 3 then
        val firstArgIsRequest = unwrapExpression(call.getArgument(0)) match
          case nameExpr: NameExpr => requestParamNames.contains(nameExpr.getNameAsString)
          case _ => false
        firstArgIsRequest && isLambdaOrMethodRefFieldAccessor(call.getArgument(1))
      else
        false
    }

  private def isLambdaOrMethodRefFieldAccessor(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr if lambdaExpr.getParameters.size() == 1 =>
        val paramName = lambdaExpr.getParameter(0).getNameAsString
        lambdaExpr.findAll(classOf[FieldAccessExpr]).asScala.exists { fa =>
          unwrapExpression(fa.getScope) match
            case nameExpr: NameExpr => nameExpr.getNameAsString == paramName
            case _ => false
        }
      case _: MethodReferenceExpr =>
        true
      case _ =>
        false

  private def isLiteralOrConstantFallback(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NullLiteralExpr => false
      case _: LiteralExpr => true
      case unaryExpr: UnaryExpr =>
        unwrapExpression(unaryExpr.getExpression).isInstanceOf[LiteralExpr]
      case fieldAccessExpr: FieldAccessExpr =>
        val name = fieldAccessExpr.getNameAsString
        fieldAccessExpr.toString == "Boolean.FALSE" ||
        fieldAccessExpr.toString == "Boolean.TRUE" ||
        isAllCapsConstant(name)
      case nameExpr: NameExpr =>
        isAllCapsConstant(nameExpr.getNameAsString)
      case methodCallExpr: MethodCallExpr =>
        isListOfCall(methodCallExpr) ||
        methodCallExpr.getNameAsString == "emptyList" ||
        methodCallExpr.getNameAsString == "emptySet" ||
        methodCallExpr.getNameAsString == "emptyMap"
      case _ =>
        false

  private def isTernaryRequestDefaultCoalescing(
    conditionalExpr: ConditionalExpr,
    requestParamNames: Set[String]
  ): Boolean =
    nullGuardedConditionalBranches(conditionalExpr).exists { case (checkedExpression, nullBranch, nonNullBranch) =>
      isRequestFieldAccess(checkedExpression, requestParamNames) &&
      sameExpression(nonNullBranch, checkedExpression) &&
      isLiteralOrConstantFallback(nullBranch)
    }

  private val noMethodLevelRequestDefaultRule = JavaLintRule(
    id = "no-method-level-request-default",
    description = "Flags service-side default coalescing on request bean fields where defaults belong on the DTO declaration",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    aliases = Set(
      "NO_METHOD_LEVEL_REQUEST_DEFAULT",
      "no_method_level_request_default",
      "method_level_request_default"
    ),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      fileIndex.methodDeclarations.flatMap { methodDeclaration =>
        val requestParamNames = methodDeclaration.getParameters.asScala.toSeq
          .filter(p => isRequestParameterType(p.getTypeAsString))
          .map(_.getNameAsString)
          .toSet

        if requestParamNames.isEmpty then Nil
        else
          methodBody(methodDeclaration).toSeq.flatMap { body =>
            val nullUtilsFindings = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
              Option.when(isNullUtilsDefaultCoalescingCall(call, requestParamNames)) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(call),
                  rule = "no-method-level-request-default",
                  message = "request field default belongs on the DTO declaration (@NotNull + initializer), not service-side coalescing"
                )
              }
            }

            val ternaryFindings = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap { conditionalExpr =>
              Option.when(isTernaryRequestDefaultCoalescing(conditionalExpr, requestParamNames)) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(conditionalExpr),
                  rule = "no-method-level-request-default",
                  message = "request field default belongs on the DTO declaration (@NotNull + initializer), not service-side coalescing"
                )
              }
            }

            nullUtilsFindings ++ ternaryFindings
          }
      }.groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private def isApiServiceOrWebPackage(packageName: String, displayPath: String): Boolean =
    packageName.endsWith(".api") || packageName.endsWith(".service") || packageName.endsWith(".web") ||
    packageName.contains(".api.") || packageName.contains(".service.") || packageName.contains(".web.") ||
    displayPath.replace('\\', '/').contains("/api/") ||
    displayPath.replace('\\', '/').contains("/service/") ||
    displayPath.replace('\\', '/').contains("/web/")

  private def isDirectParamBlankOrNullGuard(condition: Expression, paramName: String): Boolean =
    unwrapExpression(condition) match
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.OR =>
        isDirectParamBlankOrNullGuard(binaryExpr.getLeft, paramName) ||
        isDirectParamBlankOrNullGuard(binaryExpr.getRight, paramName)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.AND =>
        isDirectParamBlankOrNullGuard(binaryExpr.getLeft, paramName) ||
        isDirectParamBlankOrNullGuard(binaryExpr.getRight, paramName)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.EQUALS =>
        nullComparedExpression(binaryExpr, BinaryExpr.Operator.EQUALS).exists(isExactParamNameExpr(_, paramName))
      case methodCallExpr: MethodCallExpr if isBlankCheckCall(methodCallExpr) =>
        blankCheckExpression(methodCallExpr).exists(isExactParamNameExpr(_, paramName))
      case methodCallExpr: MethodCallExpr if isStringEmptyCheckCall(methodCallExpr) =>
        emptyCheckExpression(methodCallExpr).exists(isExactParamNameExpr(_, paramName))
      case _ =>
        false

  private def isStringEmptyCheckCall(methodCallExpr: MethodCallExpr): Boolean =
    (methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getScope.toScala.exists(_.toString == "Strings")) ||
    (methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent)

  private def isExactParamNameExpr(expression: Expression, paramName: String): Boolean =
    unwrapExpression(expression) match
      case nameExpr: NameExpr => nameExpr.getNameAsString == paramName
      case _ => false

  private val noPathParamBlankGuardRule = JavaLintRule(
    id = "no-path-param-blank-guard",
    description = "Flags dead null/blank throw guards on route-bound path parameters",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set(
      "NO_PATH_PARAM_BLANK_GUARD",
      "no_path_param_blank_guard",
      "path_param_blank_guard"
    ),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val isLayerScoped = isApiServiceOrWebPackage(fileIndex.packageName, context.displayPath)

      fileIndex.methodDeclarations.flatMap { methodDeclaration =>
        val pathParamNames = methodDeclaration.getParameters.asScala.toSeq.collect {
          case p if isPathParam(p) =>
            p.getNameAsString
          case p if isLayerScoped && rawTypeName(p.getTypeAsString) == "String" && p.getAnnotations.isEmpty =>
            p.getNameAsString
        }.toSet

        if pathParamNames.isEmpty then Nil
        else
          methodBody(methodDeclaration).toSeq.flatMap { body =>
            body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
              val hasThrow = containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)
              Option.when(hasThrow && pathParamNames.exists(name => isDirectParamBlankOrNullGuard(ifStmt.getCondition, name))) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(ifStmt),
                  rule = "no-path-param-blank-guard",
                  message = "path parameters are route-bound and never null/blank; this guard is dead code (move the invariant to the route/caller)"
                )
              }
            }
          }
      }.groupBy(finding => (finding.line, finding.message))
        .values
        .flatMap(_.headOption)
        .toSeq
        .sortBy(finding => (finding.line, finding.message))
  )

  private val singleDocWriteMethodNames = Set("replace", "insert", "upsert")

  private final case class SingleDocWriteLoopSite(
    write: MethodCallExpr,
    loop: Node,
    loopMethod: MethodDeclaration,
    helperCallOpt: Option[MethodCallExpr],
    helperMethodOpt: Option[MethodDeclaration],
    persistenceScope: Node
  )

  private def receiverCollectionOrRepositoryName(call: MethodCallExpr): Option[String] =
    call.getScope.toScala.collect {
      case nameExpr: NameExpr         => nameExpr.getNameAsString
      case fieldAccess: FieldAccessExpr => fieldAccess.getNameAsString
    }.filter(name => name.endsWith("Collection") || name.endsWith("Repository"))

  private def isSingleDocWriteCall(call: MethodCallExpr): Boolean =
    singleDocWriteMethodNames.contains(call.getNameAsString) &&
      receiverCollectionOrRepositoryName(call).isDefined

  private def isLoopConstruct(node: Node): Boolean =
    node match
      case _: ForStmt | _: ForEachStmt | _: WhileStmt | _: DoStmt => true
      case call: MethodCallExpr                                   => call.getNameAsString == "forEach"
      case _                                                      => false

  /** Walks up from a write call to the enclosing method boundary and reports which comes first:
    * a loop construct (Left) or a try-with-catch that isolates this single document (Right).
    * None = no loop and no per-doc try around the write inside its own method. */
  private def isPerDocIsolationTry(tryStmt: TryStmt): Boolean =
    !tryStmt.getCatchClauses.isEmpty &&
      tryStmt.getCatchClauses.asScala.forall(catchClause => !containsThrowStatement(catchClause.getBody))

  private def firstLoopOrPerDocTry(node: Node): Option[Either[Node, TryStmt]] =
    node.getParentNode.toScala.flatMap {
      case _: MethodDeclaration => None
      case tryStmt: TryStmt if isPerDocIsolationTry(tryStmt) => Some(Right(tryStmt))
      case parent if isLoopConstruct(parent) => Some(Left(parent))
      case parent => firstLoopOrPerDocTry(parent)
    }

  private def rangeContains(outer: Node, inner: Node): Boolean =
    (for
      outerRange <- outer.getRange.toScala
      innerRange <- inner.getRange.toScala
    yield outerRange.contains(innerRange)).getOrElse(false)

  private def isIdEqualityCall(call: MethodCallExpr): Boolean =
    call.getNameAsString == "eq" &&
      call.getArguments.size >= 1 &&
      unwrapExpression(call.getArgument(0)).toString == "\"_id\""

  private def containsIdEquality(node: Node): Boolean =
    (node match
      case call: MethodCallExpr => isIdEqualityCall(call)
      case _ => false) ||
      node.findAll(classOf[MethodCallExpr]).asScala.exists(isIdEqualityCall)

  private def containsCollectionFindById(node: Node): Boolean =
    node.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      call.getNameAsString == "find" &&
        receiverCollectionOrRepositoryName(call).isDefined &&
        call.getArguments.asScala.exists(containsIdEquality)
    }

  private def pointLookupVariableNames(method: MethodDeclaration): Set[String] =
    method.findAll(classOf[VariableDeclarator]).asScala.collect {
      case variable if variable.getInitializer.toScala.exists(containsCollectionFindById) => variable.getNameAsString
    }.toSet

  private def loopUsesPointLookup(loop: Node, method: MethodDeclaration): Boolean =
    val pointLookupNames = pointLookupVariableNames(method)
    containsCollectionFindById(loop) ||
      pointLookupNames.nonEmpty && loop.findAll(classOf[NameExpr]).asScala.exists(name => pointLookupNames.contains(name.getNameAsString))

  private def isEffectBoundaryType(typeName: String): Boolean =
    val rawType = rawTypeName(typeName)
    rawType == "Database" || Set("Client", "WebService", "Service", "Executor", "Publisher", "Cache").exists(rawType.endsWith)

  private def effectBoundaryFieldNames(fileIndex: JavaLintFileIndex): Set[String] =
    fileIndex.fieldDeclarations.flatMap { field =>
      Option.when(isEffectBoundaryType(field.getElementType.asString)) {
        field.getVariables.asScala.toSeq.map(_.getNameAsString)
      }.getOrElse(Nil)
    }.toSet

  private def containsEffectBoundary(node: Node, effectBoundaryNames: Set[String]): Boolean =
    node.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      call.getNameAsString == "beginTransaction" || directReceiverName(call).exists(effectBoundaryNames.contains)
    }

  private def hasOtherPersistenceOperation(scope: Node, write: MethodCallExpr): Boolean =
    scope.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      receiverCollectionOrRepositoryName(call).isDefined && call.ne(write)
    }

  private def hasPerItemIsolationAtCall(site: SingleDocWriteLoopSite): Boolean =
    site.helperCallOpt.flatMap(firstLoopOrPerDocTry).exists(_.isRight)

  private def isLocalHelperInvocation(call: MethodCallExpr): Boolean =
    call.getScope.isEmpty || call.getScope.toScala.exists(_.isThisExpr)

  private def hasCompetingLocalLoopCall(site: SingleDocWriteLoopSite): Boolean =
    site.helperCallOpt.exists { helperCall =>
      site.loop.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
        call.ne(helperCall) &&
          call.getNameAsString != "forEach" &&
          isLocalHelperInvocation(call)
      }
    }

  private def isHighConfidenceBatchSite(site: SingleDocWriteLoopSite, effectBoundaryNames: Set[String]): Boolean =
    !loopUsesPointLookup(site.loop, site.loopMethod) &&
      !containsEffectBoundary(site.loop, effectBoundaryNames) &&
      !containsEffectBoundary(site.persistenceScope, effectBoundaryNames) &&
      !hasOtherPersistenceOperation(site.persistenceScope, site.write) &&
      !hasPerItemIsolationAtCall(site) &&
      !hasCompetingLocalLoopCall(site)

  private def singleDocWriteLoopSites(fileIndex: JavaLintFileIndex): Seq[SingleDocWriteLoopSite] =
    val methodsByName =
      fileIndex.methodDeclarations
        .flatMap(method => methodBody(method).map(body => method.getNameAsString -> (method, body)))
        .groupMap(_._1)(_._2)

    val directSites =
      fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          body.findAll(classOf[MethodCallExpr]).asScala.toSeq
            .filter(isSingleDocWriteCall)
            .flatMap { write =>
              firstLoopOrPerDocTry(write).collect {
                case Left(loop) => SingleDocWriteLoopSite(write, loop, method, None, None, loop)
              }
            }
        }
      }

    val hopSites =
      fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val loops = body.findAll(classOf[Node]).asScala.toSeq.filter(isLoopConstruct)
          loops.flatMap { loop =>
            body.findAll(classOf[MethodCallExpr]).asScala.toSeq
              .filter(call => !isSingleDocWriteCall(call) && call.getNameAsString != method.getNameAsString)
              .filter(call => rangeContains(loop, call))
              .filterNot(call => firstLoopOrPerDocTry(call).exists(_.isRight))
              .flatMap { helperCall =>
                methodsByName.getOrElse(helperCall.getNameAsString, Nil).flatMap { case (helperMethod, helperBody) =>
                  helperBody.findAll(classOf[MethodCallExpr]).asScala.toSeq
                    .filter(isSingleDocWriteCall)
                    .flatMap { write =>
                      Option.when(firstLoopOrPerDocTry(write).isEmpty) {
                        SingleDocWriteLoopSite(write, loop, method, Some(helperCall), Some(helperMethod), helperBody)
                      }
                    }
                }
              }
          }
        }
      }

    (directSites ++ hopSites)
      .groupBy(site => lineOf(site.write))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(site => (lineOf(site.write), site.write.getNameAsString))

  private def strictBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    site.helperMethodOpt match
      case Some(helperMethod) =>
        s"single-document write '${site.write.getNameAsString}' in '${helperMethod.getNameAsString}' runs once per iteration of the loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'; collect rows and use one guarded bulkReplace/bulkInsert (skill db-mongo-operations.md > Batch persistence)"
      case None =>
        s"single-document write '${site.write.getNameAsString}' runs once per loop iteration (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'); collect rows and use one guarded bulkReplace/bulkInsert (skill db-mongo-operations.md > Batch persistence)"

  private def candidateBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    s"loop-reachable single-document write '${site.write.getNameAsString}' is a batch-persistence candidate, but cardinality or effect boundaries are not mechanically proven safe; review before batching (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}')"

  private def batchWriteFinding(
    context: JavaLintContext,
    site: SingleDocWriteLoopSite,
    rule: String,
    message: String,
    severity: String = "error"
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(site.write),
      rule = rule,
      severity = severity,
      message = message
    )

  private val noSingleDocWriteInLoopRule = JavaLintRule(
    id = "no-single-doc-write-in-loop",
    description = "Flags high-confidence local multi-document collection/repository writes executed per loop iteration instead of one batch operation",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.FieldDeclarations),
    aliases = Set(
      "NO_SINGLE_DOC_WRITE_IN_LOOP",
      "no_single_doc_write_in_loop",
      "single_doc_write_in_loop"
    ),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val effectBoundaryNames = effectBoundaryFieldNames(fileIndex)
      singleDocWriteLoopSites(fileIndex)
        .filter(site => isHighConfidenceBatchSite(site, effectBoundaryNames))
        .map(site => batchWriteFinding(context, site, "no-single-doc-write-in-loop", strictBatchWriteMessage(site)))
  )

  private val singleDocWriteInLoopCandidateRule = JavaLintRule(
    id = "single-doc-write-in-loop-candidate",
    description = "Advisory inventory of loop-reachable singular collection/repository writes whose batching safety needs human review",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.FieldDeclarations),
    aliases = Set(
      "SINGLE_DOC_WRITE_IN_LOOP_CANDIDATE",
      "single_doc_write_in_loop_candidate"
    ),
    applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
    scan = (context, fileIndex, _) =>
      val effectBoundaryNames = effectBoundaryFieldNames(fileIndex)
      singleDocWriteLoopSites(fileIndex)
        .filterNot(site => isHighConfidenceBatchSite(site, effectBoundaryNames))
        .map { site =>
          batchWriteFinding(
            context,
            site,
            "single-doc-write-in-loop-candidate",
            candidateBatchWriteMessage(site),
            severity = "warning"
          )
        }
  )
