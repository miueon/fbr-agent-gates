package com.mylocal.errorprone
import com.google.errorprone.BugPattern.SeverityLevel
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.matchers.Description
import com.google.errorprone.util.ASTHelpers
import com.google.errorprone.{BugPattern, VisitorState}
import com.sun.source.tree.{ExpressionTree, MethodInvocationTree, ReturnTree, Tree}
import com.sun.tools.javac.code.Symbol.{MethodSymbol, VarSymbol}
import com.sun.tools.javac.code.{Symbol, Type}
import kyo.{Absent, Maybe, Present}

import javax.lang.model.element.ElementKind
import scala.jdk.CollectionConverters.*

@BugPattern(
  name = "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
  summary = "@NotNull fields must be assigned before reaching a core-ng validation boundary",
  explanation = "core-ng runs Validator at several boundaries: MessagePublisher.publish, Repository full-update ops " +
    "(insert/insertIgnore/upsert/update -- partialUpdate intentionally validates partially and is excluded), " +
    "MongoCollection insert/replace, webservice response serialization, and outbound webservice-client requests. " +
    "An unassigned @NotNull field at any of these raises ValidationException (or, for Mongo, silently persists null " +
    "despite the declared contract). Flag a boundary call/return whose value is missing assignment of at least one " +
    "@NotNull field. Resolution is intra-compilation-unit (inline new, same-method local built via new DTO(), or " +
    "private same-class builder); shapes that cannot be resolved are skipped so the rule stays sound. Note: the " +
    "outbound request sink covers only webservice-client methods (those whose symbol overrides an @GET/@POST/@PUT/" +
    "@DELETE/@PATCH interface method), because only those route through RequestBeanWriter.",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "CONTRACT")
)
class NoNotNullFieldUnassignedBeforeValidation
    extends BugChecker
    with BugChecker.MethodInvocationTreeMatcher
    with BugChecker.ReturnTreeMatcher:
  private val publisherTypeName       = "core.framework.kafka.MessagePublisher"
  private val repositoryTypeName      = "core.framework.db.Repository"
  private val mongoCollectionTypeName = "core.framework.mongo.MongoCollection"
  private val notNullAnnotation       = "core.framework.api.validate.NotNull"
  private val webServiceVerbAnnotations =
    Set("GET", "POST", "PUT", "DELETE", "PATCH").map(verb => s"core.framework.api.web.service.$verb")

  private val repositoryFullUpdateMethods = Set("insert", "insertIgnore", "upsert", "update")
  private val mongoEntityMethods          = Set("insert", "replace")
  override def matchMethodInvocation(tree: MethodInvocationTree, state: VisitorState): Description =
    methodInvocationSinks(tree, state).foreach(reportUncovered(state, tree, _))
    Description.NO_MATCH

  override def matchReturn(tree: ReturnTree, state: VisitorState): Description =
    (for
      returnedExpression <- Maybe(tree.getExpression)
      sink               <- returnSink(state, returnedExpression)
    yield reportUncovered(state, tree, sink.copy(sinkTree = tree))).getOrElse(())
    Description.NO_MATCH

  private def methodInvocationSinks(tree: MethodInvocationTree, state: VisitorState): Seq[ResolvedSink] =
    publishSink(tree, state)
      .orElse(repositorySink(tree, state))
      .orElse(mongoSink(tree, state))
      .map(Seq(_))
      .getOrElse(wsClientRequestSinks(tree, state))

  private def publishSink(tree: MethodInvocationTree, state: VisitorState): Maybe[ResolvedSink] =
    Maybe
      .when(ErrorProneSupport.methodName(tree) == "publish" && receiverIsSubtypeOf(tree, state, publisherTypeName))(
        lastArgumentSink(state, tree)
      )
      .flatten

  private def repositorySink(tree: MethodInvocationTree, state: VisitorState): Maybe[ResolvedSink] =
    Maybe
      .when(
        repositoryFullUpdateMethods.contains(ErrorProneSupport.methodName(tree)) &&
          receiverIsSubtypeOf(tree, state, repositoryTypeName)
      )(firstArgumentSink(state, tree))
      .flatten

  private def mongoSink(tree: MethodInvocationTree, state: VisitorState): Maybe[ResolvedSink] =
    Maybe
      .when(
        mongoEntityMethods.contains(ErrorProneSupport.methodName(tree)) &&
          receiverIsSubtypeOf(tree, state, mongoCollectionTypeName)
      )(firstArgumentSink(state, tree))
      .flatten

  private def wsClientRequestSinks(tree: MethodInvocationTree, state: VisitorState): Seq[ResolvedSink] =
    Maybe
      .when(invokedMethodIsWebServiceClient(tree, state))(
        tree.getArguments.asScala.toSeq.flatMap(argument => argumentSink(state, argument).map(_.copy(sinkTree = tree)))
      )
      .getOrElse(Nil)

  private def returnSink(state: VisitorState, returnedExpression: ExpressionTree): Maybe[ResolvedSink] =
    Maybe.when(enclosingMethodIsWebServiceHandler(state))(argumentSink(state, returnedExpression)).flatten

  private def argumentSink(state: VisitorState, argument: ExpressionTree): Maybe[ResolvedSink] =
    Maybe(ASTHelpers.getType(argument)).flatMap { dtoType =>
      if notNullFields(dtoType, state).isEmpty then Absent
      else
        NotNullAssignmentTracing.resolveScope(state, argument, dtoType).map { case (scope, tracked) =>
          ResolvedSink(dtoType, argument, scope, tracked, argument)
        }
    }

  private def lastArgumentSink(state: VisitorState, tree: MethodInvocationTree): Maybe[ResolvedSink] =
    Maybe.fromOption(tree.getArguments.asScala.lastOption).flatMap(argumentSink(state, _)).map(_.copy(sinkTree = tree))

  private def firstArgumentSink(state: VisitorState, tree: MethodInvocationTree): Maybe[ResolvedSink] =
    Maybe.fromOption(tree.getArguments.asScala.headOption).flatMap(argumentSink(state, _)).map(_.copy(sinkTree = tree))

  private def reportUncovered(state: VisitorState, highlight: Tree, sink: ResolvedSink): Unit =
    val required = notNullFields(sink.dtoType, state)
    val (covered, hadUnresolvedEscape) = (sink.scope, sink.tracked) match
      case (Present(scope), Present(tracked)) =>
        // Prefix boundary applies only when the traced scope is the enclosing method body;
        // a builder scope is a different method whose whole body precedes its sink argument.
        val boundary =
          if NotNullAssignmentTracing.enclosingMethodBody(state).contains(scope) then Maybe(sink.sinkTree) else Absent
        NotNullAssignmentTracing.assignedFields(state, scope, tracked, boundary)
      case _ => (Set.empty[String], false)
    if !hadUnresolvedEscape then
      val uncovered = required.diff(covered)
      if uncovered.nonEmpty then
        state.reportMatch(
          buildDescription(highlight)
            .setMessage(
              s"@NotNull field(s) of '${simpleDtoName(sink.dtoType)}' reach a validation boundary without assignment: " +
                uncovered.toList.sorted.mkString(", ")
            )
            .build()
        )
  end reportUncovered

  private def receiverIsSubtypeOf(tree: MethodInvocationTree, state: VisitorState, qualifiedName: String): Boolean =
    receiverTypeOf(tree).exists { receiverType =>
      Maybe(state.getTypeFromString(qualifiedName)).exists(supertype =>
        ASTHelpers.isSubtype(receiverType, supertype, state)
      )
    }

  private def receiverTypeOf(tree: MethodInvocationTree): Maybe[Type] =
    ErrorProneSupport.receiverOf(tree).flatMap(expression => Maybe(ASTHelpers.getType(expression)))

  private def invokedMethodIsWebServiceClient(tree: MethodInvocationTree, state: VisitorState): Boolean =
    methodHasWebServiceVerbAnnotation(ASTHelpers.getSymbol(tree), state)

  private def enclosingMethodIsWebServiceHandler(state: VisitorState): Boolean =
    NotNullAssignmentTracing
      .enclosingMethod(state)
      .flatMap(methodTree => Maybe(ASTHelpers.getSymbol(methodTree)))
      .exists(methodHasWebServiceVerbAnnotation(_, state))

  private def methodHasWebServiceVerbAnnotation(symbol: Symbol, state: VisitorState): Boolean =
    symbol != null &&
      (hasAnyWebServiceVerbAnnotation(symbol, state) ||
        ASTHelpers
          .findSuperMethods(symbol.asInstanceOf[MethodSymbol], state.getTypes)
          .asScala
          .exists(hasAnyWebServiceVerbAnnotation(_, state)))

  private def hasAnyWebServiceVerbAnnotation(symbol: Symbol, state: VisitorState): Boolean =
    webServiceVerbAnnotations.exists(annotation => ASTHelpers.hasAnnotation(symbol, annotation, state))

  private final case class ResolvedSink(
      dtoType: Type,
      highlight: Tree,
      scope: Maybe[Tree],
      tracked: Maybe[VarSymbol],
      sinkTree: Tree
  )

  private def notNullFields(dtoType: Type, state: VisitorState): Set[String] =
    Maybe(dtoType.asElement) match
      case Absent =>
        Set.empty
      case Present(element) =>
        enclosedFieldSymbols(element)
          .filter(_.getKind == ElementKind.FIELD)
          .filter(symbol => ASTHelpers.hasAnnotation(symbol, notNullAnnotation, state))
          .map(_.getSimpleName.toString)
          .toSet

  // a TypeSymbol whose member scope is not completed (classpath types, or synthesized types such as the bottom
  // type of a `null` return) reports `members() == null`, and javac's getEnclosedElements throws on it; such a
  // type has no reachable @NotNull fields, so it is treated as fieldless instead of crashing the scan
  private def enclosedFieldSymbols(element: Symbol): Seq[Symbol] =
    element match
      case typeSymbol: Symbol.TypeSymbol if typeSymbol.members() == null => Nil
      case symbol => symbol.getEnclosedElements.asScala.collect { case enclosed: Symbol => enclosed }.toSeq

  private def simpleDtoName(dtoType: Type): String =
    Maybe(dtoType.asElement).map(_.getSimpleName.toString).getOrElse(dtoType.toString)
end NoNotNullFieldUnassignedBeforeValidation
