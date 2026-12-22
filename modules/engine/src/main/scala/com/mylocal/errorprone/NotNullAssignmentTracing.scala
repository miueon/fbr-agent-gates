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

import javax.lang.model.element.Modifier
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object NotNullAssignmentTracing:
  private val maxInterproceduralDepth = 3

  def resolveScope(
      state: VisitorState,
      valueExpression: ExpressionTree,
      dtoType: Type
  ): Option[(Option[Tree], Option[VarSymbol])] =
    valueExpression match
      case _: NewClassTree =>
        Some((None, None))
      case identifier: IdentifierTree =>
        resolveLocalScope(state, identifier, dtoType)
      case invocation: MethodInvocationTree =>
        resolveBuilderScope(state, invocation, dtoType)
      case _ =>
        None

  def resolveLocalScope(
      state: VisitorState,
      identifier: IdentifierTree,
      dtoType: Type
  ): Option[(Option[Tree], Option[VarSymbol])] =
    ErrorProneSupport.symbolOf(identifier).flatMap { tracked =>
      enclosingMethodBody(state).flatMap { body =>
        localInitializer(state, body, tracked).flatMap {
          case _: NewClassTree =>
            Some((Some(body), Some(tracked)))
          case invocation: MethodInvocationTree =>
            resolveBuilderScope(state, invocation, dtoType)
          case _ =>
            None
        }
      }
    }

  def localInitializer(state: VisitorState, scopeTree: Tree, tracked: VarSymbol): Option[ExpressionTree] =
    Option(TreePath.getPath(state.getPath.getCompilationUnit, scopeTree)).flatMap { scopePath =>
      val result = mutable.ListBuffer.empty[ExpressionTree]
      new TreePathScanner[Unit, Unit]:
        override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
          if ErrorProneSupport.symbolOf(variableTree).contains(tracked) then
            Option(variableTree.getInitializer).foreach(result += _)
          super.visitVariable(variableTree, unused)
      .scan(scopePath, ())
      result.headOption
    }

  def resolveBuilderScope(
      state: VisitorState,
      invocation: MethodInvocationTree,
      dtoType: Type
  ): Option[(Option[Tree], Option[VarSymbol])] =
    Option(ASTHelpers.getSymbol(invocation)).collect { case methodSymbol: MethodSymbol => methodSymbol }.flatMap {
      builderSymbol =>
        if !builderSymbol.getModifiers.contains(Modifier.PRIVATE) then None
        else
          enclosingClass(state).flatMap(findMemberMethod(_, builderSymbol)).filter(_.getBody != null).flatMap {
            builderTree =>
              Option(TreePath.getPath(state.getPath.getCompilationUnit, builderTree.getBody))
                .flatMap(dtoLocals(state, _, dtoType).headOption)
                .map(tracked => (Some(builderTree.getBody), Some(tracked)))
          }
    }

  def dtoLocals(state: VisitorState, scopePath: TreePath, dtoType: Type): Seq[VarSymbol] =
    val hits = mutable.ListBuffer.empty[VarSymbol]
    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        Option(variableTree.getInitializer).collect { case creation: NewClassTree => creation }.foreach { creation =>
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
    Option(TreePath.getPath(state.getPath.getCompilationUnit, scopeTree)) match
      case None =>
        (Set.empty, false)
      case Some(scopePath) =>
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
            Option(ASTHelpers.getSymbol(invocationTree))
              .collect { case methodSymbol: MethodSymbol => methodSymbol }
              .foreach { methodSymbol =>
                invocationTree.getArguments.asScala.zipWithIndex.foreach { (argument, index) =>
                  if trackedSymbols.exists(symbol => ErrorProneSupport.symbolOf(argument).contains(symbol)) then
                    escapes += (methodSymbol -> index)
                }
              }
            super.visitMethodInvocation(invocationTree, unused)
        .scan(scopePath, ())

        val (calleeFields, calleeUnresolved) =
          if depth >= maxInterproceduralDepth then (Set.empty[String], escapes.nonEmpty)
          else
            escapes.foldLeft((Set.empty[String], false)) { (accumulated, escape) =>
              val (calleeSymbol, argIndexOfTracked) = escape
              calleeAssignedFields(state, calleeSymbol, argIndexOfTracked, trackedSymbols, depth, visitedCallees) match
                case None                       => (accumulated._1, true)
                case Some((fields, unresolved)) => (accumulated._1 ++ fields, accumulated._2 || unresolved)
            }
        (directFields.toSet ++ calleeFields, calleeUnresolved)

  def calleeAssignedFields(
      state: VisitorState,
      calleeSymbol: MethodSymbol,
      argIndexOfTracked: Int,
      trackedSymbols: Set[VarSymbol],
      depth: Int,
      visitedCallees: Set[Symbol]
  ): Option[(Set[String], Boolean)] =
    if !calleeSymbol.getModifiers.contains(Modifier.PRIVATE) then None
    else if visitedCallees.contains(calleeSymbol) then Some((Set.empty, false))
    else
      enclosingClass(state).flatMap(findMemberMethod(_, calleeSymbol)) match
        case None => None
        case Some(calleeTree) =>
          if calleeTree.getBody == null then None
          else
            calleeTree.getParameters.asScala.lift(argIndexOfTracked) match
              case None => None
              case Some(parameterTree) =>
                Option(ASTHelpers.getSymbol(parameterTree)) match
                  case Some(parameterSymbol: VarSymbol) =>
                    Some(
                      traceAssignedFields(
                        state,
                        calleeTree.getBody,
                        trackedSymbols + parameterSymbol,
                        depth + 1,
                        visitedCallees + calleeSymbol
                      )
                    )
                  case _ => None

  def sameDtoType(state: VisitorState, creation: NewClassTree, dtoType: Type): Boolean =
    Option(ASTHelpers.getType(creation)).exists(creationType => ASTHelpers.isSameType(creationType, dtoType, state))

  def enclosingMethodBody(state: VisitorState): Option[Tree] =
    enclosingMethod(state).filter(_.getBody != null).map(_.getBody)

  def enclosingMethod(state: VisitorState): Option[MethodTree] =
    Iterator
      .iterate(state.getPath)(_.getParentPath)
      .takeWhile(_ != null)
      .map(_.getLeaf)
      .collectFirst { case methodTree: MethodTree => methodTree }

  def enclosingClass(state: VisitorState): Option[ClassTree] =
    Iterator
      .iterate(state.getPath)(_.getParentPath)
      .takeWhile(_ != null)
      .map(_.getLeaf)
      .collectFirst { case classTree: ClassTree => classTree }

  def findMemberMethod(classTree: ClassTree, symbol: MethodSymbol): Option[MethodTree] =
    classTree.getMembers.asScala.collectFirst {
      case methodTree: MethodTree if ASTHelpers.getSymbol(methodTree) == symbol => methodTree
    }
end NotNullAssignmentTracing
