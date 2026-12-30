package com.mylocal.errorprone
import com.google.errorprone.VisitorState
import com.google.errorprone.util.ASTHelpers
import com.sun.source.tree.{
  AssignmentTree,
  ClassTree,
  ExpressionTree,
  IdentifierTree,
  MemberSelectTree,
  MethodInvocationTree,
  MethodTree,
  NewClassTree,
  Tree,
  VariableTree
}
import com.sun.source.util.{TreePath, TreePathScanner}
import com.sun.tools.javac.code.Symbol.{MethodSymbol, VarSymbol}
import com.sun.tools.javac.code.{Symbol, Type}
import kyo.{Absent, Maybe, Present}

import javax.lang.model.element.Modifier
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object NotNullAssignmentTracing:
  private val maxInterproceduralDepth = 3

  def resolveScope(
      state: VisitorState,
      valueExpression: ExpressionTree,
      dtoType: Type
  ): Maybe[(Maybe[Tree], Maybe[VarSymbol])] =
    valueExpression match
      case _: NewClassTree =>
        Present((Absent, Absent))
      case identifier: IdentifierTree =>
        resolveLocalScope(state, identifier, dtoType)
      case invocation: MethodInvocationTree =>
        resolveBuilderScope(state, invocation, dtoType)
      case _ =>
        Absent

  // The sink call itself is not an escape of the tracked value: it is the boundary this checker
  // evaluates, so it must be excluded from unresolved-escape collection. Every other callee still
  // counts, because an unresolved earlier helper may or may not assign the remaining fields.
  def escapeCandidates(
      state: VisitorState,
      invocationTree: MethodInvocationTree,
      trackedSymbols: Set[VarSymbol]
  ): Seq[(MethodSymbol, Int)] =
    if state.getPath.getLeaf eq invocationTree then Nil
    else
      Maybe(ASTHelpers.getSymbol(invocationTree))
        .collect { case methodSymbol: MethodSymbol => methodSymbol }
        .map(methodSymbol =>
          invocationTree.getArguments.asScala.zipWithIndex.collect {
            case (argument, index)
                if trackedSymbols.exists(symbol => ErrorProneSupport.symbolOf(argument).contains(symbol)) =>
              methodSymbol -> index
          }.toSeq
        )
        .getOrElse(Nil)

  def resolveLocalScope(
      state: VisitorState,
      identifier: IdentifierTree,
      dtoType: Type
  ): Maybe[(Maybe[Tree], Maybe[VarSymbol])] =
    ErrorProneSupport.symbolOf(identifier).flatMap { tracked =>
      enclosingMethodBody(state).flatMap { body =>
        localInitializer(state, body, tracked).flatMap {
          case _: NewClassTree =>
            Present((Present(body), Present(tracked)))
          case invocation: MethodInvocationTree =>
            resolveBuilderScope(state, invocation, dtoType)
          case _ =>
            Absent
        }
      }
    }

  def localInitializer(state: VisitorState, scopeTree: Tree, tracked: VarSymbol): Maybe[ExpressionTree] =
    Maybe(TreePath.getPath(state.getPath.getCompilationUnit, scopeTree)).flatMap { scopePath =>
      val result = mutable.ListBuffer.empty[ExpressionTree]
      new TreePathScanner[Unit, Unit]:
        override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
          if ErrorProneSupport.symbolOf(variableTree).contains(tracked) then
            Maybe(variableTree.getInitializer).foreach(result += _)
          super.visitVariable(variableTree, unused)
      .scan(scopePath, ())
      Maybe.fromOption(result.headOption)
    }

  def resolveBuilderScope(
      state: VisitorState,
      invocation: MethodInvocationTree,
      dtoType: Type
  ): Maybe[(Maybe[Tree], Maybe[VarSymbol])] =
    Maybe(ASTHelpers.getSymbol(invocation)).collect { case methodSymbol: MethodSymbol => methodSymbol }.flatMap {
      builderSymbol =>
        if !builderSymbol.getModifiers.contains(Modifier.PRIVATE) then Absent
        else
          enclosingClass(state).flatMap(findMemberMethod(_, builderSymbol)).filter(_.getBody != null).flatMap {
            builderTree =>
              Maybe(TreePath.getPath(state.getPath.getCompilationUnit, builderTree.getBody))
                .flatMap(scopePath => Maybe.fromOption(dtoLocals(state, scopePath, dtoType).headOption))
                .map(tracked => (Present(builderTree.getBody), Present(tracked)))
          }
    }

  def dtoLocals(state: VisitorState, scopePath: TreePath, dtoType: Type): Seq[VarSymbol] =
    val hits = mutable.ListBuffer.empty[VarSymbol]
    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        Maybe(variableTree.getInitializer).collect { case creation: NewClassTree => creation }.foreach { creation =>
          if sameDtoType(state, creation, dtoType) then ErrorProneSupport.symbolOf(variableTree).foreach(hits += _)
        }
        super.visitVariable(variableTree, unused)
    .scan(scopePath, ())
    hits.toSeq

  def assignedFields(state: VisitorState, scopeTree: Tree, tracked: VarSymbol): (Set[String], Boolean) =
    traceAssignedFields(state, scopeTree, Set(tracked), depth = 0, Set.empty)

  // Returns the fields assigned to any tracked symbol within scope plus whether the tracked value
  // escapes into a callee the checker cannot resolve (non-private or cross-class helper, or depth
  // exhausted). An unresolved escape means coverage cannot be proven, so the caller must skip
  // flagging to stay sound instead of reporting a false positive.
  def traceAssignedFields(
      state: VisitorState,
      scopeTree: Tree,
      trackedSymbols: Set[VarSymbol],
      depth: Int,
      visitedCallees: Set[Symbol]
  ): (Set[String], Boolean) =
    Maybe(TreePath.getPath(state.getPath.getCompilationUnit, scopeTree)) match
      case Absent =>
        (Set.empty, false)
      case Present(scopePath) =>
        val directFields = mutable.Set.empty[String]
        val escapes      = mutable.ListBuffer.empty[(MethodSymbol, Int)]
        new TreePathScanner[Unit, Unit]:
          override def visitAssignment(assignmentTree: AssignmentTree, unused: Unit): Unit =
            assignmentTree.getVariable match
              case memberSelect: MemberSelectTree =>
                if trackedSymbols.exists(symbol =>
                    ErrorProneSupport.symbolOf(memberSelect.getExpression).contains(symbol)
                  )
                then directFields += memberSelect.getIdentifier.toString
              case _ => ()
            super.visitAssignment(assignmentTree, unused)
          override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
            escapes ++= escapeCandidates(state, invocationTree, trackedSymbols)
            super.visitMethodInvocation(invocationTree, unused)
        .scan(scopePath, ())

        val (calleeFields, calleeUnresolved) =
          if depth >= maxInterproceduralDepth then (Set.empty[String], escapes.nonEmpty)
          else
            escapes.foldLeft((Set.empty[String], false)) { (accumulated, escape) =>
              val (calleeSymbol, argIndexOfTracked) = escape
              calleeAssignedFields(state, calleeSymbol, argIndexOfTracked, trackedSymbols, depth, visitedCallees) match
                case Absent                        => (accumulated._1, true)
                case Present((fields, unresolved)) => (accumulated._1 ++ fields, accumulated._2 || unresolved)
            }
        (directFields.toSet ++ calleeFields, calleeUnresolved)

  def calleeAssignedFields(
      state: VisitorState,
      calleeSymbol: MethodSymbol,
      argIndexOfTracked: Int,
      trackedSymbols: Set[VarSymbol],
      depth: Int,
      visitedCallees: Set[Symbol]
  ): Maybe[(Set[String], Boolean)] =
    if !calleeSymbol.getModifiers.contains(Modifier.PRIVATE) then Absent
    else if visitedCallees.contains(calleeSymbol) then Present((Set.empty, false))
    else
      enclosingClass(state).flatMap(findMemberMethod(_, calleeSymbol)) match
        case Absent => Absent
        case Present(calleeTree) =>
          if calleeTree.getBody == null then Absent
          else
            Maybe.fromOption(calleeTree.getParameters.asScala.lift(argIndexOfTracked)) match
              case Absent => Absent
              case Present(parameterTree) =>
                Maybe(ASTHelpers.getSymbol(parameterTree)) match
                  case Present(parameterSymbol: VarSymbol) =>
                    Present(
                      traceAssignedFields(
                        state,
                        calleeTree.getBody,
                        trackedSymbols + parameterSymbol,
                        depth + 1,
                        visitedCallees + calleeSymbol
                      )
                    )
                  case _ => Absent

  def sameDtoType(state: VisitorState, creation: NewClassTree, dtoType: Type): Boolean =
    Maybe(ASTHelpers.getType(creation)).exists(creationType => ASTHelpers.isSameType(creationType, dtoType, state))

  def enclosingMethodBody(state: VisitorState): Maybe[Tree] =
    enclosingMethod(state).filter(_.getBody != null).map(_.getBody)

  def enclosingMethod(state: VisitorState): Maybe[MethodTree] =
    Maybe.fromOption(
      Iterator
        .iterate(state.getPath)(_.getParentPath)
        .takeWhile(_ != null)
        .map(_.getLeaf)
        .collectFirst { case methodTree: MethodTree => methodTree }
    )

  def enclosingClass(state: VisitorState): Maybe[ClassTree] =
    Maybe.fromOption(
      Iterator
        .iterate(state.getPath)(_.getParentPath)
        .takeWhile(_ != null)
        .map(_.getLeaf)
        .collectFirst { case classTree: ClassTree => classTree }
    )

  def findMemberMethod(classTree: ClassTree, symbol: MethodSymbol): Maybe[MethodTree] =
    Maybe.fromOption(classTree.getMembers.asScala.collectFirst {
      case methodTree: MethodTree if ASTHelpers.getSymbol(methodTree) == symbol => methodTree
    })
end NotNullAssignmentTracing
