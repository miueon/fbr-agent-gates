package com.mylocal.errorprone
import com.google.errorprone.util.ASTHelpers
import com.sun.source.tree.{
  AssignmentTree,
  CompoundAssignmentTree,
  DoWhileLoopTree,
  EnhancedForLoopTree,
  ExpressionTree,
  ForLoopTree,
  IdentifierTree,
  IfTree,
  MemberSelectTree,
  MethodInvocationTree,
  Tree,
  VariableTree,
  WhileLoopTree
}
import com.sun.source.util.{TreePath, TreePathScanner}
import com.sun.tools.javac.code.Symbol
import com.sun.tools.javac.code.Symbol.VarSymbol
import kyo.{Absent, Maybe}

import scala.collection.mutable

object ErrorProneSupport:
  val parameterMutatorNames: Set[String] =
    Set(
      "add",
      "addAll",
      "clear",
      "compute",
      "computeIfAbsent",
      "computeIfPresent",
      "merge",
      "offer",
      "poll",
      "pop",
      "push",
      "put",
      "putAll",
      "remove",
      "removeAll",
      "replace",
      "replaceAll",
      "retainAll",
      "set",
      "sort"
    )

  val accumulatorMutatorNames: Set[String] =
    parameterMutatorNames ++ Set("append")

  val mutableAccumulatorTypes: Set[String] =
    Set(
      "java.util.ArrayDeque",
      "java.util.ArrayList",
      "java.util.HashMap",
      "java.util.HashSet",
      "java.util.LinkedHashMap",
      "java.util.LinkedHashSet",
      "java.util.LinkedList",
      "java.util.TreeMap",
      "java.util.TreeSet",
      "java.util.concurrent.ConcurrentHashMap"
    )

  def symbolOf(tree: Tree): Maybe[VarSymbol] =
    Maybe(ASTHelpers.getSymbol(tree)).collect { case symbol: VarSymbol => symbol }

  def startPosition(tree: Tree): Int =
    ASTHelpers.getStartPosition(tree)

  def receiverOf(invocation: MethodInvocationTree): Maybe[ExpressionTree] =
    invocation.getMethodSelect match
      case memberSelect: MemberSelectTree =>
        Maybe(memberSelect.getExpression)
      case _ =>
        Absent

  def methodName(invocation: MethodInvocationTree): String =
    invocation.getMethodSelect match
      case memberSelect: MemberSelectTree => memberSelect.getIdentifier.toString
      case other                          => other.toString

  def isBooleanType(variableTree: VariableTree): Boolean =
    Maybe(ASTHelpers.getType(variableTree)).exists { declaredType =>
      val typeName = declaredType.toString
      typeName == "boolean" || typeName == "java.lang.Boolean"
    }

  def isInsideBranchOrLoop(path: TreePath): Boolean =
    ancestorExists(path) {
      case _: IfTree | _: ForLoopTree | _: EnhancedForLoopTree | _: WhileLoopTree | _: DoWhileLoopTree => true
      case _                                                                                           => false
    }

  def isInsideLoop(path: TreePath): Boolean =
    ancestorExists(path) {
      case _: ForLoopTree | _: EnhancedForLoopTree | _: WhileLoopTree | _: DoWhileLoopTree => true
      case _                                                                               => false
    }

  private def ancestorExists(path: TreePath)(predicate: Tree => Boolean): Boolean =
    Iterator
      .iterate(path.getParentPath)(_.getParentPath)
      .takeWhile(_ != null)
      .exists(currentPath => predicate(currentPath.getLeaf))

  def collectIdentifierReads(path: TreePath, trackedSymbols: Map[VarSymbol, Int]): Set[VarSymbol] =
    val hits = mutable.Set.empty[VarSymbol]
    new TreePathScanner[Unit, Unit]:
      override def visitIdentifier(tree: IdentifierTree, unused: Unit): Unit =
        symbolOf(tree).foreach { symbol =>
          trackedSymbols.get(symbol).foreach { firstMutationPos =>
            if startPosition(tree) > firstMutationPos then hits += symbol
          }
        }
        super.visitIdentifier(tree, unused)
    .scan(path, ())
    hits.toSet

  def looksMutableAccumulator(variableTree: VariableTree): Boolean =
    Maybe(variableTree.getInitializer).exists { initializer =>
      val initializerTypeName = Maybe(ASTHelpers.getType(initializer)).map(typeName => rawTypeName(typeName.toString))
      val declaredTypeName    = Maybe(ASTHelpers.getType(variableTree)).map(typeName => rawTypeName(typeName.toString))
      initializerTypeName.exists(mutableAccumulatorTypes.contains) ||
      declaredTypeName.exists(typeName =>
        mutableAccumulatorTypes.contains(typeName) ||
          typeName.startsWith("java.util.List") ||
          typeName.startsWith("java.util.Set") ||
          typeName.startsWith("java.util.Map") ||
          typeName.startsWith("java.util.Collection")
      )
    }

  private def rawTypeName(typeName: String): String =
    typeName.takeWhile(_ != '<')

  def isMutationReceiverIdentifier(path: TreePath, mutatorNames: Set[String]): Boolean =
    Maybe(path.getParentPath).exists { parentPath =>
      parentPath.getLeaf match
        case memberSelect: MemberSelectTree if memberSelect.getExpression eq path.getLeaf =>
          Maybe(parentPath.getParentPath).exists { grandParentPath =>
            grandParentPath.getLeaf match
              case invocation: MethodInvocationTree if invocation.getMethodSelect eq memberSelect =>
                mutatorNames.contains(methodName(invocation))
              case _ =>
                false
          }
        case _ =>
          false
    }

  def isAssignmentLeftHandSide(path: TreePath): Boolean =
    Maybe(path.getParentPath).exists { parentPath =>
      parentPath.getLeaf match
        case assignment: AssignmentTree =>
          assignment.getVariable eq path.getLeaf
        case compoundAssignment: CompoundAssignmentTree =>
          compoundAssignment.getVariable eq path.getLeaf
        case _ =>
          false
    }
end ErrorProneSupport
