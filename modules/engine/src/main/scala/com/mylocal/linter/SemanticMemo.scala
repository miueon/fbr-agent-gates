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

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Try

def qualifiedClassName(packageName: String, className: String): String =
  Option.when(packageName.nonEmpty)(s"$packageName.$className").getOrElse(className)

def nestedOwnerQualifiedName(packageName: String, qualifiedName: String): Option[String] =
  val prefix        = Option.when(packageName.nonEmpty)(s"$packageName.").getOrElse("")
  val relativeName  = qualifiedName.stripPrefix(prefix)
  val relativeParts = relativeName.split('.').toList

  relativeParts match
    case owner :: _ :: _ =>
      Some(qualifiedClassName(packageName, owner))
    case _ =>
      None

final class JavaLintSemanticMemo(fileIndex: JavaLintFileIndex, provenanceEngine: NonNullProvenanceEngine):
  private val resolvedMethodOwnerCache = mutable.Map.empty[MethodCallExpr, Option[String]]
  private val typeDescriptionCache     = mutable.Map.empty[Expression, Option[String]]
  private val crossDtoNestedOwnerCache = mutable.Map.empty[FieldDeclaration, Option[String]]
  private val privateHelperAnalysisCache =
    mutable.Map.empty[ClassOrInterfaceDeclaration, PrivateHelperTopology.Analysis]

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
          Option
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
      call.getScope.toScala.exists(scope => typeDescription(scope).exists(looksLikeStreamType)) ||
      call.toString.contains(".stream()") ||
      streamRootText(call).exists(rootText =>
        rootText.contains(".stream(") ||
          rootText.matches(""".*\bStream\.(of|concat|iterate|generate|empty)\s*\(.*""")
      )

  lazy val streamMethodCallAnalyses: Seq[StreamMethodCallAnalysis] =
    fileIndex.methodCalls.collect {
      case call if streamRelevantMethodNames.contains(call.getNameAsString) =>
        val isStream        = looksLikeStreamCall(call)
        val scopeMethodCall = call.getScope.toScala.collect { case innerCall: MethodCallExpr => innerCall }
        StreamMethodCallAnalysis(
          call = call,
          isStreamCall = isStream,
          isAdjacentMap =
            call.getNameAsString == "map" && scopeMethodCall.exists(_.getNameAsString == "map") && isStream,
          isAdjacentFilter =
            call.getNameAsString == "filter" && scopeMethodCall.exists(_.getNameAsString == "filter") && isStream,
          isOutermostMapOrFilter = isMapOrFilterCall(call) && parentMapOrFilterCall(call).isEmpty,
          contiguousMapFilterStageCount =
            Option.when(isMapOrFilterCall(call))(contiguousMapFilterStageCount(call)).getOrElse(0),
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
  private val parsedUnits = mutable.Map.empty[Path, Option[CompilationUnit]]
  private val fileTexts   = mutable.Map.empty[Path, String]
  // JavaParser AST nodes implement structural equals/hashCode, so caches must be identity-based to stay file-scoped
  private val expressionCache = new java.util.IdentityHashMap[Expression, NullProvenance]()
  private val parameterCache  = new java.util.IdentityHashMap[MethodDeclaration, mutable.Map[Int, NullProvenance]]()
  private val inProgressParameters = new java.util.IdentityHashMap[MethodDeclaration, mutable.Set[Int]]()
  private val passthroughCache     = mutable.Map.empty[String, Option[Int]]
  private val candidateFilesCache  = mutable.Map.empty[String, Seq[Path]]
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
      case castExpr: CastExpr             => provenanceOf(castExpr.getExpression)
      case methodCallExpr: MethodCallExpr => callResultProvenance(methodCallExpr)
      case _                              => NullProvenance.NotProven

  private def fieldOrLocalProvenance(expression: Expression): NullProvenance =
    trustedFieldProvenance(expression).getOrElse(localOrParameterProvenance(expression))

  private def trustedFieldProvenance(expression: Expression): Option[NullProvenance] =
    AnnotationContractRules
      .resolvedAnnotatedFieldContract(expression)
      .filter(contract => contract.hasNotNull && contract.isTrustedContractSource)
      .map(contract => NullProvenance.ProvenNonNull(Vector(s"${contract.originLabel} (@NotNull)")))

  private def localOrParameterProvenance(expression: Expression): NullProvenance =
    val name = unwrapExpression(expression) match
      case nameExpr: NameExpr                                                      => nameExpr.getNameAsString
      case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr => fieldAccessExpr.getNameAsString
      case _                                                                       => return NullProvenance.NotProven

    expression.findAncestor(classOf[MethodDeclaration]).toScala match
      case None => NullProvenance.NotProven
      case Some(method) =>
        val resolvedLocal = unwrapExpression(expression) match
          case reference: NameExpr => Try(reference.resolve()).toOption
          case _                   => None
        if resolvedLocal.isEmpty || resolvedLocal.exists(_.isField) then return NullProvenance.NotProven
        val body = method.getBody.toScala
        val parameterIndex = method.getParameters.asScala.zipWithIndex
          .collectFirst { case (parameter, index) if parameter.getNameAsString == name => index }
        val hasLocalDeclaration =
          body.exists(_.findAll(classOf[VariableDeclarator]).asScala.exists(_.getNameAsString == name))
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
    end match
  end localOrParameterProvenance

  // flow-insensitive must-over-assignments: any declaration initializer or assignment whose right side is NotProven collapses the local
  private def localNameProvenance(bodyOpt: Option[BlockStmt], name: String): NullProvenance =
    bodyOpt match
      case None       => NullProvenance.NotProven
      case Some(body) => localNameProvenance(body, name)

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
        declarator.getInitializer.toScala.map(provenanceOf).getOrElse(NullProvenance.NotProven)
      )
      val assignmentValues = assignments.map(assignExpr => provenanceOf(assignExpr.getValue))
      NullProvenance.joinAll(declarationValues ++ assignmentValues)
  end localNameProvenance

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
    Try(methodCallExpr.resolve()).toOption.collect { case javaParserMethod: JavaParserMethodDeclaration =>
      javaParserMethod.getWrappedNode
    }

  // simple passthrough summary: a source method whose whole body is exactly `return <parameter>;`
  private def passthroughParameterIndex(signature: String, declaration: MethodDeclaration): Option[Int] =
    passthroughCache.getOrElseUpdate(
      signature,
      declaration.getBody.toScala.flatMap { body =>
        val statements = body.getStatements.asScala.toSeq
        Option
          .when(statements.sizeIs == 1) {
            statements.head match
              case returnStmt: ReturnStmt =>
                returnStmt.getExpression.toScala.flatMap {
                  case returnedName: NameExpr =>
                    declaration.getParameters.asScala.zipWithIndex
                      .collectFirst {
                        case (parameter, index) if parameter.getNameAsString == returnedName.getNameAsString => index
                      }
                  case _ => None
                }
              case _ => None
          }
          .flatten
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
    val isStatic  = modifiers.contains(Modifier.Keyword.STATIC)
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
  private def closedTypeCallerProvenance(
      method: MethodDeclaration,
      signature: String,
      parameterIndex: Int
  ): NullProvenance =
    outermostEnclosingType(method) match
      case None => NullProvenance.NotProven
      case Some(scope) =>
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
    val packageName = method
      .findCompilationUnit()
      .toScala
      .flatMap(_.getPackageDeclaration.toScala)
      .map(_.getNameAsString)
      .getOrElse("")
    val evidence = candidateFilesByName(method.getNameAsString).map { path =>
      parsedUnit(path) match
        case None => NullProvenance.NotProven
        case Some(unit) if unit.getPackageDeclaration.toScala.map(_.getNameAsString).getOrElse("") == packageName =>
          candidateFileProvenance(path, method.getNameAsString, signature, parameterIndex)
        case Some(_) => NullProvenance.ProvenNonNull(Vector.empty)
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
      case None => NullProvenance.NotProven // unparseable candidate file: fail open
      case Some(cu) =>
        val rawText     = fileTexts.getOrElseUpdate(path, Try(Files.readString(path)).toOption.getOrElse(""))
        val stripped    = PlacementRepoIndex.stripCommentsAndLiterals(rawText)
        val namePattern = s"\\b$methodName\\b".r
        // a name that survives only inside string literals hints at reflective access: fail open
        if namePattern.findFirstIn(stripped).isEmpty && namePattern.findFirstIn(rawText).isDefined then
          NullProvenance.NotProven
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
        case Right(Some(resolvedSignature)) if resolvedSignature == signature =>
          Option
            .when(call.getArguments.size() > parameterIndex)(provenanceOf(call.getArgument(parameterIndex)))
            .getOrElse(NullProvenance.NotProven)
        case Right(_) => NullProvenance.ProvenNonNull(Vector.empty) // verified call to a different method: not a caller
        case Left(_) => NullProvenance.NotProven // unresolvable same-name call: potential open caller
    }
    if callerEdges.isEmpty then NullProvenance.NotProven
    else
      NullProvenance.joinAll(callerEdges) match
        case proven: NullProvenance.ProvenNonNull if proven.originLabels.nonEmpty => proven
        case _                                                                    => NullProvenance.NotProven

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
      productionCallerFilesCache = Some(production)
      production
    }
end NonNullProvenanceEngine
