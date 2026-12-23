package com.mylocal.linter

import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  TypeDeclaration,
  VariableDeclarator
}
import com.github.javaparser.ast.expr.{
  AssignExpr,
  CastExpr,
  ConditionalExpr,
  Expression,
  FieldAccessExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr
}
import com.github.javaparser.ast.stmt.{BlockStmt, DoStmt, ForEachStmt, ForStmt, ReturnStmt, WhileStmt}
import com.github.javaparser.ast.{CompilationUnit, Modifier, Node}
import com.github.javaparser.resolution.declarations.ResolvedMethodDeclaration
import com.github.javaparser.symbolsolver.javaparsermodel.declarations.JavaParserMethodDeclaration
import com.mylocal.tooling.RepoMetadata
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

def maybeFromOptional[A](optional: java.util.Optional[A]): Maybe[A] =
  if optional.isPresent then Present(optional.get) else Absent

extension [A](optional: java.util.Optional[A]) def toMaybe: Maybe[A] = maybeFromOptional(optional)

def qualifiedClassName(packageName: String, className: String): String =
  Maybe.when(packageName.nonEmpty)(s"$packageName.$className").getOrElse(className)

def nestedOwnerQualifiedName(packageName: String, qualifiedName: String): Maybe[String] =
  val prefix        = Maybe.when(packageName.nonEmpty)(s"$packageName.").getOrElse("")
  val relativeName  = qualifiedName.stripPrefix(prefix)
  val relativeParts = relativeName.split('.').toList

  relativeParts match
    case owner :: _ :: _ =>
      Present(qualifiedClassName(packageName, owner))
    case _ =>
      Absent

final class JavaLintSemanticMemo(fileIndex: JavaLintFileIndex, provenanceEngine: NonNullProvenanceEngine):
  private val resolvedMethodOwnerCache = mutable.Map.empty[MethodCallExpr, Maybe[String]]
  private val typeDescriptionCache     = mutable.Map.empty[Expression, Maybe[String]]
  private val crossDtoNestedOwnerCache = mutable.Map.empty[FieldDeclaration, Maybe[String]]
  private val privateHelperAnalysisCache =
    mutable.Map.empty[ClassOrInterfaceDeclaration, PrivateHelperTopology.Analysis]

  // trusted @NotNull provenance query shared by every provenance-consuming rule
  def provenanceOf(expression: Expression): NullProvenance = provenanceEngine.provenanceOf(expression)

  def parameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
    provenanceEngine.parameterProvenance(method, parameterIndex)

  def resolvedMethodOwner(call: MethodCallExpr): Maybe[String] =
    resolvedMethodOwnerCache.getOrElseUpdate(
      call,
      Result.catching[Throwable](call.resolve().declaringType().getQualifiedName).toMaybe
    )

  def typeDescription(expression: Expression): Maybe[String] =
    typeDescriptionCache.getOrElseUpdate(
      expression,
      Result
        .catching[Throwable](expression.calculateResolvedType())
        .toMaybe
        .map(resolvedType =>
          Result.catching[Throwable](resolvedType.describe()).toMaybe.getOrElse(resolvedType.toString)
        )
    )

  def crossDtoNestedOwnerQualifiedName(field: FieldDeclaration): Maybe[String] =
    crossDtoNestedOwnerCache.getOrElseUpdate(
      field,
      Result
        .catching[Throwable](field.getElementType.resolve())
        .toMaybe
        .filter(_.isReferenceType)
        .flatMap(resolvedType => maybeFromOptional(resolvedType.asReferenceType().getTypeDeclaration))
        .flatMap { declaration =>
          Maybe
            .when(declaration.getPackageName.startsWith("app.")) {
              nestedOwnerQualifiedName(declaration.getPackageName, declaration.getQualifiedName)
            }
            .flatten
        }
    )

  def privateHelperAnalysis(typeDecl: ClassOrInterfaceDeclaration): PrivateHelperTopology.Analysis =
    privateHelperAnalysisCache.getOrElseUpdate(typeDecl, PrivateHelperTopology.analyze(typeDecl))

  def looksLikeStreamCall(call: MethodCallExpr): Boolean =
    resolvedMethodOwner(call).exists(looksLikeStreamType) ||
      maybeFromOptional(call.getScope).exists(scope => typeDescription(scope).exists(looksLikeStreamType)) ||
      call.toString.contains(".stream()") ||
      streamRootText(call).exists(rootText =>
        rootText.contains(".stream(") ||
          rootText.matches(""".*\bStream\.(of|concat|iterate|generate|empty)\s*\(.*""")
      )

  lazy val streamMethodCallAnalyses: Seq[StreamMethodCallAnalysis] =
    fileIndex.methodCalls.collect {
      case call if streamRelevantMethodNames.contains(call.getNameAsString) =>
        val isStream        = looksLikeStreamCall(call)
        val scopeMethodCall = maybeFromOptional(call.getScope).collect { case innerCall: MethodCallExpr => innerCall }
        StreamMethodCallAnalysis(
          call = call,
          isStreamCall = isStream,
          isAdjacentMap =
            call.getNameAsString == "map" && scopeMethodCall.exists(_.getNameAsString == "map") && isStream,
          isAdjacentFilter =
            call.getNameAsString == "filter" && scopeMethodCall.exists(_.getNameAsString == "filter") && isStream,
          isOutermostMapOrFilter = isMapOrFilterCall(call) && parentMapOrFilterCall(call).isEmpty,
          contiguousMapFilterStageCount =
            Maybe.when(isMapOrFilterCall(call))(contiguousMapFilterStageCount(call)).getOrElse(0),
          isCollectorsToListCollect = call.getNameAsString == "collect" &&
            call.getArguments.size() == 1 &&
            isCollectorsToListCall(call.getArgument(0)) &&
            isStream
        )
    }
end JavaLintSemanticMemo

// tiny must-analysis lattice for trusted @NotNull provenance: NotProven is the conservative fallback for enforcement
sealed trait NullProvenance:
  def isProven: Boolean

  def join(other: NullProvenance): NullProvenance

object NullProvenance:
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

// demand-driven backward provenance:
//   candidate null-sensitive sink -> operand -> local defs/aliases -> formal parameters -> production callers -> trusted @NotNull origins
// never eagerly traces @NotNull fields forward; fails open (NotProven) on containers, polymorphism, unresolved symbols, and non-trivial transforms
final class NonNullProvenanceEngine(
    env: ModuleSemanticEnv,
    root: Path,
    metadata: RepoMetadata
):
  private val parsedUnits = mutable.Map.empty[Path, Maybe[CompilationUnit]]
  private val fileTexts   = mutable.Map.empty[Path, String]
  // JavaParser AST nodes implement structural equals/hashCode, so caches must be identity-based to stay file-scoped
  private val expressionCache = new java.util.IdentityHashMap[Expression, NullProvenance]()
  private val parameterCache  = new java.util.IdentityHashMap[MethodDeclaration, mutable.Map[Int, NullProvenance]]()
  private val inProgressParameters = new java.util.IdentityHashMap[MethodDeclaration, mutable.Set[Int]]()
  private val passthroughCache     = mutable.Map.empty[String, Maybe[Int]]
  private val candidateFilesCache  = mutable.Map.empty[String, Seq[Path]]
  private var productionCallerFilesCache: Maybe[Seq[Path]] = Absent

  def provenanceOf(expression: Expression): NullProvenance =
    Maybe(expressionCache.get(expression)).getOrElse {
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
      case castExpr: CastExpr             => provenanceOf(castExpr.getExpression)
      case methodCallExpr: MethodCallExpr => callResultProvenance(methodCallExpr)
      case _                              => NullProvenance.NotProven

  private def fieldOrLocalProvenance(expression: Expression): NullProvenance =
    trustedFieldProvenance(expression).getOrElse(localOrParameterProvenance(expression))

  private def trustedFieldProvenance(expression: Expression): Maybe[NullProvenance] =
    AnnotationContractRules
      .resolvedAnnotatedFieldContract(expression)
      .filter(contract => contract.hasNotNull && contract.isTrustedContractSource)
      .map(contract => NullProvenance.ProvenNonNull(Vector(s"${contract.originLabel} (@NotNull)")))

  private def localOrParameterProvenance(expression: Expression): NullProvenance =
    val name = unwrapExpression(expression) match
      case nameExpr: NameExpr                                                      => nameExpr.getNameAsString
      case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr => fieldAccessExpr.getNameAsString
      case _                                                                       => return NullProvenance.NotProven

    maybeFromOptional(expression.findAncestor(classOf[MethodDeclaration])) match
      case Absent => NullProvenance.NotProven
      case Present(method) =>
        val resolvedLocal = unwrapExpression(expression) match
          case reference: NameExpr => Result.catching[Throwable](reference.resolve()).toMaybe
          case _                   => Absent
        if resolvedLocal.isEmpty || resolvedLocal.exists(_.isField) then return NullProvenance.NotProven
        val body = maybeFromOptional(method.getBody)
        val parameterIndex = Maybe.fromOption(
          method.getParameters.asScala.zipWithIndex
            .collectFirst { case (parameter, index) if parameter.getNameAsString == name => index }
        )
        val hasLocalDeclaration =
          body.exists(_.findAll(classOf[VariableDeclarator]).asScala.exists(_.getNameAsString == name))
        parameterIndex match
          case Present(index) if !hasLocalDeclaration =>
            val reassigned = body.exists(_.findAll(classOf[AssignExpr]).asScala.exists { assignment =>
              assignment.getTarget.isNameExpr && assignment.getTarget.asNameExpr().getNameAsString == name
            })
            if reassigned then NullProvenance.NotProven else parameterProvenance(method, index)
          // a local declaration shadowing a parameter, or a name that is neither parameter nor local, stays unproven
          case _ =>
            if hasLocalDeclaration then localNameProvenance(body, name)
            else NullProvenance.NotProven
    end match
  end localOrParameterProvenance

  // flow-insensitive must-over-assignments: any declaration initializer or assignment whose right side is NotProven collapses the local
  private def localNameProvenance(bodyOpt: Maybe[BlockStmt], name: String): NullProvenance =
    bodyOpt match
      case Absent        => NullProvenance.NotProven
      case Present(body) => localNameProvenance(body, name)

  private def localNameProvenance(body: BlockStmt, name: String): NullProvenance =
    val declarations = body.findAll(classOf[VariableDeclarator]).asScala.toSeq.filter(_.getNameAsString == name)
    val assignments = body.findAll(classOf[AssignExpr]).asScala.toSeq.filter { assignExpr =>
      unwrapExpression(assignExpr.getTarget) match
        case target: NameExpr => target.getNameAsString == name
        case _                => false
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
      val declarationValues = declarations.map(declarator =>
        maybeFromOptional(declarator.getInitializer).map(provenanceOf).getOrElse(NullProvenance.NotProven)
      )
      val assignmentValues = assignments.map(assignExpr => provenanceOf(assignExpr.getValue))
      NullProvenance.joinAll(declarationValues ++ assignmentValues)
  end localNameProvenance

  private def callResultProvenance(methodCallExpr: MethodCallExpr): NullProvenance =
    resolvedSourceMethod(methodCallExpr) match
      case Present(declaration) if declaration.isStatic || declaration.isPrivate || declaration.isFinal =>
        declarationSignature(declaration) match
          case Present(signature) =>
            passthroughParameterIndex(signature, declaration) match
              case Present(parameterIndex) if methodCallExpr.getArguments.size() > parameterIndex =>
                provenanceOf(methodCallExpr.getArgument(parameterIndex))
              case _ => NullProvenance.NotProven
          case Absent => NullProvenance.NotProven
      case _ => NullProvenance.NotProven

  private def resolvedSourceMethod(methodCallExpr: MethodCallExpr): Maybe[MethodDeclaration] =
    Result.catching[Throwable](methodCallExpr.resolve()).toMaybe.collect {
      case javaParserMethod: JavaParserMethodDeclaration =>
        javaParserMethod.getWrappedNode
    }

  // simple passthrough summary: a source method whose whole body is exactly `return <parameter>;`
  private def passthroughParameterIndex(signature: String, declaration: MethodDeclaration): Maybe[Int] =
    passthroughCache.getOrElseUpdate(
      signature,
      maybeFromOptional(declaration.getBody).flatMap { body =>
        val statements = body.getStatements.asScala.toSeq
        Maybe
          .when(statements.sizeIs == 1) {
            statements.head match
              case returnStmt: ReturnStmt =>
                maybeFromOptional(returnStmt.getExpression).flatMap {
                  case returnedName: NameExpr =>
                    Maybe.fromOption(
                      declaration.getParameters.asScala.zipWithIndex
                        .collectFirst {
                          case (parameter, index) if parameter.getNameAsString == returnedName.getNameAsString => index
                        }
                    )
                  case _ => Absent
                }
              case _ => Absent
          }
          .flatten
      }
    )

  def parameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
    Maybe(parameterCache.get(method)).flatMap(map => Maybe.fromOption(map.get(parameterIndex))) match
      case Present(cached) => cached
      case Absent =>
        val inProgress = Maybe(inProgressParameters.get(method)).getOrElse {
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
          val results = Maybe(parameterCache.get(method)).getOrElse {
            val created = mutable.Map.empty[Int, NullProvenance]
            parameterCache.put(method, created)
            created
          }
          results.update(parameterIndex, computed)
          computed

  private def computeParameterProvenance(method: MethodDeclaration, parameterIndex: Int): NullProvenance =
    val modifiers = method.getModifiers.asScala.toSeq.map(_.getKeyword)
    val isStatic  = modifiers.contains(Modifier.Keyword.STATIC)
    val isPrivate = modifiers.contains(Modifier.Keyword.PRIVATE)
    // Public/protected entrypoints remain open until external caller closure is established.
    if method.isPublic || method.isProtected || (!isStatic && !isPrivate) then return NullProvenance.NotProven

    declarationSignature(method) match
      case Absent => NullProvenance.NotProven
      case Present(signature) =>
        if isPrivate then closedTypeCallerProvenance(method, signature, parameterIndex)
        else closureCallerProvenance(method, signature, parameterIndex)

  private def declarationSignature(method: MethodDeclaration): Maybe[String] =
    Result.catching[Throwable](method.resolve().getQualifiedSignature).toMaybe

  private def resolvedCallSignature(call: MethodCallExpr): Result[Unit, Maybe[String]] =
    Result.catching[Throwable](call.resolve().getQualifiedSignature) match
      case Result.Success(signature) => Result.succeed(Present(signature))
      case Result.Failure(_)         => Result.fail(())
      case Result.Panic(t)           => throw t

// private helper: the enclosing top-level type is the complete caller scope
  private def closedTypeCallerProvenance(
      method: MethodDeclaration,
      signature: String,
      parameterIndex: Int
  ): NullProvenance =
    outermostEnclosingType(method) match
      case Absent => NullProvenance.NotProven
      case Present(scope) =>
        val calls =
          scope.findAll(classOf[MethodCallExpr]).asScala.toSeq.filter(_.getNameAsString == method.getNameAsString)
        val methodRefs =
          scope.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.filter(_.getIdentifier == method.getNameAsString)
        if methodRefs.nonEmpty then NullProvenance.NotProven
        else callerJoin(calls, signature, parameterIndex)

  // static non-private helper: callers may live in this module and in any module that transitively depends on it
  private def closureCallerProvenance(
      method: MethodDeclaration,
      signature: String,
      parameterIndex: Int
  ): NullProvenance =
    val packageName = maybeFromOptional(method.findCompilationUnit())
      .flatMap(unit => maybeFromOptional(unit.getPackageDeclaration))
      .map(_.getNameAsString)
      .getOrElse("")
    val evidence = candidateFilesByName(method.getNameAsString).map { path =>
      parsedUnit(path) match
        case Absent => NullProvenance.NotProven
        case Present(unit)
            if maybeFromOptional(unit.getPackageDeclaration).map(_.getNameAsString).getOrElse("") == packageName =>
          candidateFileProvenance(path, method.getNameAsString, signature, parameterIndex)
        case Present(_) => NullProvenance.ProvenNonNull(Vector.empty)
    }
    NullProvenance.joinAll(evidence) match
      case proven: NullProvenance.ProvenNonNull if proven.originLabels.nonEmpty => proven
      case _                                                                    => NullProvenance.NotProven
  end closureCallerProvenance

  private def candidateFileProvenance(
      path: Path,
      methodName: String,
      signature: String,
      parameterIndex: Int
  ): NullProvenance =
    parsedUnit(path) match
      case Absent => NullProvenance.NotProven // unparseable candidate file: fail open
      case Present(cu) =>
        val rawText =
          fileTexts.getOrElseUpdate(path, Result.catching[Throwable](Files.readString(path)).toMaybe.getOrElse(""))
        val stripped    = PlacementRepoIndex.stripCommentsAndLiterals(rawText)
        val namePattern = s"\\b$methodName\\b".r
        // a name that survives only inside string literals hints at reflective access: fail open
        if Maybe
            .fromOption(namePattern.findFirstIn(stripped))
            .isEmpty && Maybe.fromOption(namePattern.findFirstIn(rawText)).nonEmpty
        then NullProvenance.NotProven
        else
          val calls      = cu.findAll(classOf[MethodCallExpr]).asScala.toSeq.filter(_.getNameAsString == methodName)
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
        case Result.Success(Present(resolvedSignature)) if resolvedSignature == signature =>
          Maybe
            .when(call.getArguments.size() > parameterIndex)(provenanceOf(call.getArgument(parameterIndex)))
            .getOrElse(NullProvenance.NotProven)
        case Result.Success(_) =>
          NullProvenance.ProvenNonNull(Vector.empty) // verified call to a different method: not a caller
        case Result.Failure(_) => NullProvenance.NotProven // unresolvable same-name call: potential open caller
        case Result.Panic(t)   => throw t
    }
    if callerEdges.isEmpty then NullProvenance.NotProven
    else
      NullProvenance.joinAll(callerEdges) match
        case proven: NullProvenance.ProvenNonNull if proven.originLabels.nonEmpty => proven
        case _                                                                    => NullProvenance.NotProven
  end callerJoin

  private def outermostEnclosingType(node: Node): Maybe[TypeDeclaration[?]] =
    val ancestors = Iterator
      .iterate(maybeFromOptional(node.getParentNode))(_.flatMap(parent => maybeFromOptional(parent.getParentNode)))
      .takeWhile(_.nonEmpty)
      .flatten
      .toList
    Maybe.fromOption(ancestors.collect { case typeDecl: TypeDeclaration[?] => typeDecl }.lastOption)

  private def parsedUnit(path: Path): Maybe[CompilationUnit] =
    parsedUnits.getOrElseUpdate(
      path,
      Result
        .catching[Throwable](env.parser.parse(path))
        .toMaybe
        .flatMap(parseResult =>
          if parseResult.isSuccessful && parseResult.getResult.isPresent then Present(parseResult.getResult.get)
          else Absent
        )
    )

  private def candidateFilesByName(methodName: String): Seq[Path] =
    candidateFilesCache.getOrElseUpdate(
      methodName,
      productionCallerFiles.flatMap { path =>
        val text =
          fileTexts.getOrElseUpdate(path, Result.catching[Throwable](Files.readString(path)).toMaybe.getOrElse(""))
        Maybe.when(text.isEmpty || Maybe.fromOption(s"\\b$methodName\\b".r.findFirstIn(text)).nonEmpty)(path).toChunk
      }
    )

  private def productionCallerFiles: Seq[Path] =
    productionCallerFilesCache.getOrElse {
      val files =
        if env.module.path == adHocModuleName then
          PlacementRepoIndex.walkJavaFiles(root.resolve("tools/fixtures/java-lint"))
        else
          val dependents = metadata.modules.values.filter { module =>
            metadata.transitiveProjectDependencies(module.path).exists(_.path == env.module.path)
          }
          (env.module +: dependents.toSeq).distinct.flatMap(module =>
            PlacementRepoIndex.walkJavaFiles(module.directory)
          )
      val production = files.filter { path =>
        val normalized = path.toString.replace('\\', '/')
        (normalized.contains("/src/main/java/") || normalized.contains("/src/dev/java/") ||
          (env.module.path == adHocModuleName && normalized.contains("/tools/fixtures/java-lint/"))) &&
        !normalized.contains("/src/test/java/")
      }
      productionCallerFilesCache = Present(production)
      production
    }
end NonNullProvenanceEngine
