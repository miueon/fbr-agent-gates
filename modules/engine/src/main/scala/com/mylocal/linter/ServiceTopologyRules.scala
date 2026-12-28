package com.mylocal.linter
import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  MethodDeclaration,
  RecordDeclaration,
  TypeDeclaration
}
import com.github.javaparser.ast.expr.{
  Expression,
  FieldAccessExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr
}
import com.github.javaparser.ast.stmt.{ExpressionStmt, ReturnStmt, Statement}
import com.github.javaparser.ast.{Modifier, Node}
import com.github.javaparser.resolution.declarations.ResolvedMethodDeclaration
import com.github.javaparser.symbolsolver.javaparsermodel.declarations.JavaParserMethodDeclaration
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object PrivateHelperTopology:
  final case class MisplacedHelper(helper: MethodDeclaration, ownerGroup: String, separators: Seq[MethodDeclaration])
  final case class Analysis(misplaced: Seq[MisplacedHelper], orphans: Seq[MethodDeclaration])

  def analyze(typeDecl: ClassOrInterfaceDeclaration): Analysis =
    val memberMethods: Seq[(MethodDeclaration, Int)] =
      typeDecl.getMembers.asScala.toSeq.zipWithIndex.collect { case (method: MethodDeclaration, index) =>
        (method, index)
      }
    val methodGroups: Map[String, Seq[(MethodDeclaration, Int)]] = memberMethods.groupBy(_._1.getNameAsString)
    val (entrypointGroups, helperGroups) =
      methodGroups.partition((_, members) => members.exists((method, _) => !isPrivateMethod(method)))

    val entrypointGroupOf: Map[MethodDeclaration, String] =
      entrypointGroups.flatMap((name, members) => members.map((method, _) => method -> name))

    val callEdges: Seq[(Maybe[MethodDeclaration], MethodDeclaration)] =
      (typeDecl
        .findAll(classOf[MethodCallExpr])
        .asScala
        .toSeq ++ typeDecl.findAll(classOf[MethodReferenceExpr]).asScala.toSeq)
        .flatMap(expr => resolvedTargetIn(expr, typeDecl).map(target => (callerMethodIn(expr, typeDecl), target)))

    val callerEvidence: Set[MethodDeclaration] = callEdges.map(_._2).toSet
    val callersOf: Map[MethodDeclaration, Set[MethodDeclaration]] =
      callEdges.foldLeft(Map.empty[MethodDeclaration, Set[MethodDeclaration]]) {
        case (acc, (Present(caller), target)) => acc.updated(target, acc.getOrElse(target, Set.empty) + caller)
        case (acc, _)                         => acc
      }

    def entrypointGroupsReaching(helper: MethodDeclaration): Set[String] =
      val owners  = mutable.Set.empty[String]
      val visited = mutable.Set.empty[MethodDeclaration]
      val pending = mutable.Queue.empty[MethodDeclaration]
      pending ++= callersOf.getOrElse(helper, Set.empty)
      while pending.nonEmpty do
        val method = pending.dequeue()
        if !visited.contains(method) then
          visited += method
          Maybe.fromOption(entrypointGroupOf.get(method)) match
            case Present(group) => owners += group
            case Absent         => pending ++= callersOf.getOrElse(method, Set.empty)
      owners.toSet

    val orphans =
      helperGroups.values.flatten
        .map((method, _) => method)
        .filterNot(callerEvidence.contains)
        .toSeq
        .sortBy(_.getRange.map(_.begin.line).orElse(-1))

    val entrypointSpans: Map[String, (Int, Int)] =
      entrypointGroups.view
        .mapValues(members =>
          val positions = members.map(_._2)
          (positions.min, positions.max)
        )
        .toMap

    val misplaced =
      helperGroups.toSeq.flatMap((helperName, members) =>
        val ownerSets       = members.map((method, _) => entrypointGroupsReaching(method))
        val ownerCandidates = ownerSets.filter(_.size == 1).map(_.head).distinct
        val exclusiveOwner =
          Maybe.when(ownerSets.nonEmpty && ownerSets.forall(_.size == 1) && ownerCandidates.size == 1)(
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
          Maybe.when(separators.nonEmpty)(MisplacedHelper(members.head._1, owner, separators))
        }
      )

    Analysis(
      misplaced = misplaced.sortBy(misplaced => misplaced.helper.getRange.map(_.begin.line).orElse(-1)),
      orphans = orphans
    )
  end analyze

  private def isPrivateMethod(method: MethodDeclaration): Boolean =
    method.getModifiers.asScala.exists(_.getKeyword == Modifier.Keyword.PRIVATE)

  private def enclosingTypeOf(node: Node): Maybe[TypeDeclaration[?]] =
    node.findAncestor(classOf[TypeDeclaration[?]]).toMaybe

  private def resolvedTargetIn(expr: Node, typeDecl: ClassOrInterfaceDeclaration): Maybe[MethodDeclaration] =
    val resolved = expr match
      case call: MethodCallExpr           => Result.catching[Throwable](call.resolve()).toMaybe
      case reference: MethodReferenceExpr => Result.catching[Throwable](reference.resolve()).toMaybe
      case _                              => Absent
    resolved
      .collect { case parsed: JavaParserMethodDeclaration => parsed.getWrappedNode }
      .filter(target => enclosingTypeOf(target).exists(_ `eq` typeDecl))
      .orElse(expr match
        case call: MethodCallExpr => unresolvedSameTypeFallback(call, typeDecl)
        case _                    => Absent)

  // JavaParser cannot resolve call sites whose argument types depend on nested lambda inference
  // (e.g. inside Collectors.mapping); when such resolution fails and the type declares exactly one
  // unambiguous same-name arity-compatible method, the unqualified call can only target that method.
  private def unresolvedSameTypeFallback(
      call: MethodCallExpr,
      typeDecl: ClassOrInterfaceDeclaration
  ): Maybe[MethodDeclaration] =
    if call.getScope.isPresent then Absent
    else
      val candidates = typeDecl.getMethods.asScala.toSeq.filter(method =>
        method.getNameAsString == call.getNameAsString && arityCompatible(method, call)
      )
      candidates match
        case Seq(single) => Present(single)
        case _           => Absent

  private def arityCompatible(method: MethodDeclaration, call: MethodCallExpr): Boolean =
    val declared               = method.getParameters.size()
    val supplied               = call.getArguments.size()
    val lastParameterIsVarargs = declared > 0 && method.getParameters.get(declared - 1).isVarArgs
    supplied == declared || (lastParameterIsVarargs && supplied >= declared - 1)

  private def callerMethodIn(expr: Node, typeDecl: ClassOrInterfaceDeclaration): Maybe[MethodDeclaration] =
    expr
      .findAncestor(classOf[MethodDeclaration])
      .toMaybe
      .filter(method => enclosingTypeOf(method).exists(_ `eq` typeDecl))
end PrivateHelperTopology

object ServiceTopologyRules:
  val scanThinServiceRelay: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      for
        serviceClass <- enclosingServiceClass(method).toChunk
        body         <- methodBody(method).toChunk
        if body.getStatements.size() == 1
        call         <- singleMethodCall(body.getStatement(0)).toChunk
        receiverName <- directReceiverName(call).toChunk
        if injectedDependencyFields(serviceClass).contains(receiverName)
        if simplePassThroughArguments(method, call)
      yield LintFinding(
        file = context.displayPath,
        line = lineOf(method),
        rule = "shape-service-forbid-thin-service-relay",
        message =
          s"method '${method.getNameAsString}' only renames parameters into '${receiverName}.${call.getNameAsString}(...)'. Decision question: does this method own boundary semantics (validation, refinement, transaction scope, error mapping, selection, aggregation) that justify the extra hop, or is it a middleman whose callers can reach the dependency directly? Keep the first, remove the second",
        severity = Severity.Warning
      )
    }

  val thinServiceRelayApplicable: JavaLintContext => Boolean = _.displayPath.endsWith("Service.java")

  val scanTrivialConverterWrapper: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      for
        _ <- enclosingServiceClass(method).toChunk
        if method.isPrivate
        body <- methodBody(method).toChunk
        if body.getStatements.size() == 1
        call         <- singleMethodCall(body.getStatement(0)).toChunk
        receiverName <- directReceiverName(call).toChunk
        if receiverName.endsWith("Converter")
        if simplePassThroughArguments(method, call)
      yield LintFinding(
        file = context.displayPath,
        line = lineOf(method),
        rule = "shape-service-forbid-trivial-converter-wrapper",
        message =
          s"private helper '${method.getNameAsString}' only renames direct converter call '$receiverName.${call.getNameAsString}(...)'"
      )
    }

  val trivialConverterWrapperApplicable: JavaLintContext => Boolean = _.displayPath.endsWith("Service.java")

  val scanTrivialPrivateForwardingHelper: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      for
        serviceClass <- enclosingServiceClass(method).toChunk
        if method.isPrivate
        body <- methodBody(method).toChunk
        if body.getStatements.size() == 1
        call <- body
          .getStatement(0)
          .match
            case returnStmt: ReturnStmt =>
              returnStmt.getExpression.toMaybe.collect { case callExpr: MethodCallExpr => callExpr }
            case _ => Absent
        receiverName <- directReceiverName(call)
        if !injectedDependencyFields(serviceClass).contains(receiverName)
        if !receiverName.endsWith("Converter")
        if simplePassThroughArguments(method, call)
      yield LintFinding(
        file = context.displayPath,
        line = lineOf(method),
        rule = "no-trivial-private-forwarding-helper",
        message =
          s"private helper '${method.getNameAsString}' only forwards its parameters to '$receiverName.${call.getNameAsString}(...)'; inline the call at its call sites unless the helper names a semantic predicate, constraint or policy",
        severity = Severity.Warning
      )
    }

  val trivialPrivateForwardingHelperApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath) && context.displayPath.endsWith("Service.java")

  val scanManagedOwnerNoStaticMethod: RuleScan = (context, fileIndex, _) =>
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

  val managedOwnerNoStaticMethodApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  val scanPrivateHelperLocality: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { typeDecl =>
      PrivateHelperTopology.analyze(typeDecl).misplaced.map { misplaced =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(misplaced.helper),
          rule = "private-helper-locality",
          severity = Severity.Warning,
          message =
            s"private helper '${misplaced.helper.getNameAsString}' is called only by the '${misplaced.ownerGroup}' entrypoint group but unrelated method(s) ${misplaced.separators.map(separator => s"'${separator.getNameAsString}'").distinct.mkString(", ")} separate them; place exclusive helpers (and helpers they own, transitively) directly after the owning entrypoint cluster, and shared helpers in a shared private section below the exclusive clusters"
        )
      }
    }

  val privateHelperLocalityApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val scanOrphanPrivateHelper: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { typeDecl =>
      PrivateHelperTopology.analyze(typeDecl).orphans.map { orphan =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(orphan),
          rule = "orphan-private-helper",
          severity = Severity.Warning,
          message =
            s"private method '${orphan.getNameAsString}' in '${typeDecl.getNameAsString}' has no resolved callers in this class; orphan private helpers are dead-code candidates - delete it, or wire it into an entrypoint if it still carries live behavior"
        )
      }
    }

  val orphanPrivateHelperApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val scanServiceCapabilityCohesion: RuleScan = (context, fileIndex, _) =>
    if !isServicePackageName(fileIndex.packageName) then Nil
    else if isDirectlyUnderServiceRoot(fileIndex.packageName) then
      fileIndex.compilationUnit.getTypes.asScala.toSeq.flatMap(typeDecl => serviceRootStrandFindings(context, typeDecl))
    else
      mechanicsBucketSegmentAfterService(fileIndex.packageName).toChunk.flatMap { bucket =>
        fileIndex.compilationUnit.getTypes.asScala.toSeq.map(typeDecl =>
          mechanicsBucketFinding(context, typeDecl, bucket)
        )
      }

  val serviceCapabilityCohesionApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  private def singleMethodCall(statement: Statement): Maybe[MethodCallExpr] =
    statement match
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toMaybe.collect { case call: MethodCallExpr => call }
      case expressionStmt: ExpressionStmt =>
        expressionStmt.getExpression match
          case call: MethodCallExpr => Present(call)
          case _                    => Absent
      case _ =>
        Absent

  private def simplePassThroughArguments(method: MethodDeclaration, call: MethodCallExpr): Boolean =
    val parameterNames = method.getParameters.asScala.toList.map(_.getNameAsString)
    val argumentNames  = call.getArguments.asScala.toList.map(simpleArgumentName)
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

  private def enclosingServiceClass(method: MethodDeclaration): Maybe[ClassOrInterfaceDeclaration] =
    method
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .filter(_.getNameAsString.endsWith("Service"))

  private def injectedDependencyFields(serviceClass: ClassOrInterfaceDeclaration): Set[String] =
    serviceClass.getFields.asScala.toSeq
      .filter(_.getAnnotations.asScala.exists(_.getNameAsString == "Inject"))
      .flatMap(_.getVariables.asScala.toSeq.map(_.getNameAsString))
      .toSet

  enum OwnerShape:
    case ManagedOwner, StaticNamespace, Unclassified

  def hasInjectAnnotatedField(typeDecl: ClassOrInterfaceDeclaration): Boolean =
    typeDecl.getFields.asScala.toSeq.exists(field =>
      field.getAnnotations.asScala.toSeq.exists(_.getNameAsString == "Inject")
    )

  def isStaticOnlyNamespace(typeDecl: ClassOrInterfaceDeclaration): Boolean =
    !typeDecl.isInterface &&
      !typeDecl.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.ABSTRACT) &&
      typeDecl.getFields.asScala.toSeq.forall(field =>
        field.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC)
      ) &&
      typeDecl.getMethods.asScala.toSeq.exists(method =>
        method.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC)
      ) &&
      typeDecl.getMethods.asScala.toSeq.forall(method =>
        method.getModifiers.asScala.toSeq.exists(_.getKeyword == Modifier.Keyword.STATIC)
      )

  def ownerShapeOf(typeDecl: ClassOrInterfaceDeclaration, context: JavaLintContext): OwnerShape =
    if typeDecl.isInterface then OwnerShape.Unclassified
    else if hasInjectAnnotatedField(typeDecl) then OwnerShape.ManagedOwner
    else if PlacementRepoIndex.load(context.root).isBindTarget(typeDecl.getNameAsString, context.absolutePath) then
      OwnerShape.ManagedOwner
    else if isStaticOnlyNamespace(typeDecl) then OwnerShape.StaticNamespace
    else OwnerShape.Unclassified

  def isServicePackageName(packageName: String): Boolean =
    packageName.split('.').contains("service")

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
    Maybe.fromOption(packageName.split('.').lastOption).contains("service")

  private def mechanicsBucketSegmentAfterService(packageName: String): Maybe[String] =
    Maybe.fromOption(packageName.split('.').sliding(2).collectFirst {
      case Array("service", segment) if implementationMechanicsPackageSegments.contains(segment) => segment
    })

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
    Maybe
      .when(consumers >= 2)(
        capabilityCohesionFinding(
          context,
          line,
          s"'$name' sits directly under the service root and is referenced by $consumers other production file(s) of this module; a genuinely shared capability model belongs with its cohesive business capability - service/<capability>/model for shared models, service/<capability>/ for collaborators - reuse an existing capability vocabulary or identify the real one, and leave this advisory unresolved when ownership is genuinely ambiguous instead of inventing a name"
        )
      )
      .toChunk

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
      severity = Severity.Warning,
      message = detail
    )
end ServiceTopologyRules
