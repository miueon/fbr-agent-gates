package com.mylocal.errorprone
import com.google.errorprone.BugPattern.SeverityLevel
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.matchers.Description
import com.google.errorprone.{BugPattern, VisitorState}
import com.sun.source.tree.{
  AssignmentTree,
  ClassTree,
  CompoundAssignmentTree,
  ConditionalExpressionTree,
  DoWhileLoopTree,
  ExpressionStatementTree,
  ForLoopTree,
  IdentifierTree,
  IfTree,
  LambdaExpressionTree,
  MemberSelectTree,
  MethodInvocationTree,
  MethodTree,
  NewClassTree,
  ReturnTree,
  Tree,
  UnaryTree,
  VariableTree,
  WhileLoopTree
}
import com.sun.source.util.{TreePath, TreePathScanner}
import com.sun.tools.javac.code.Symbol
import com.sun.tools.javac.code.Symbol.VarSymbol
import kyo.Maybe

import javax.lang.model.element.ElementKind
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

final case class BooleanFlagInfo(
    symbol: VarSymbol,
    declaration: VariableTree,
    declarationPos: Int
)

final case class MutableAccumulatorInfo(
    symbol: VarSymbol,
    declaration: VariableTree,
    declarationPos: Int
)

@BugPattern(
  name = "NO_PARAMETER_MUTATION",
  summary = "Parameters should remain immutable inside methods",
  explanation =
    "Symbol-resolved against the enclosing method's own parameter declarations: flags direct parameter reassignment, " +
      "compound assignment, increment/decrement, and common mutator calls on a parameter receiver. An ordinary local " +
      "is not a parameter, so local reassignment passes; field assignment passes too because a DTO builder owns its " +
      "own fields. This is the single canonical owner of the rule.",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "IMMUTABILITY")
)
class NoParameterMutation extends BugChecker with BugChecker.MethodTreeMatcher:
  override def matchMethod(tree: MethodTree, state: VisitorState): Description =
    val trackedParameters =
      tree.getParameters.asScala.toSeq.flatMap(parameter => ErrorProneSupport.symbolOf(parameter)).toSet
    if trackedParameters.isEmpty || tree.getBody == null then Description.NO_MATCH
    else
      new TreePathScanner[Unit, Unit]:
        override def visitAssignment(assignmentTree: AssignmentTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(assignmentTree.getVariable).filter(trackedParameters.contains).foreach {
            parameterSymbol =>
              state.reportMatch(
                buildDescription(assignmentTree)
                  .setMessage(s"parameter '${parameterSymbol.getSimpleName}' is reassigned; bind a new local instead")
                  .build()
              )
          }
          super.visitAssignment(assignmentTree, unused)

        override def visitCompoundAssignment(compoundAssignmentTree: CompoundAssignmentTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(compoundAssignmentTree.getVariable).filter(trackedParameters.contains).foreach {
            parameterSymbol =>
              state.reportMatch(
                buildDescription(compoundAssignmentTree)
                  .setMessage(s"parameter '${parameterSymbol.getSimpleName}' is mutated with a compound assignment")
                  .build()
              )
          }
          super.visitCompoundAssignment(compoundAssignmentTree, unused)

        override def visitUnary(unaryTree: UnaryTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(unaryTree.getExpression).filter(trackedParameters.contains).foreach {
            parameterSymbol =>
              val kind = unaryTree.getKind
              if kind.name().contains("INCREMENT") || kind.name().contains("DECREMENT") then
                state.reportMatch(
                  buildDescription(unaryTree)
                    .setMessage(s"parameter '${parameterSymbol.getSimpleName}' is incremented/decremented in place")
                    .build()
                )
          }
          super.visitUnary(unaryTree, unused)

        override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
          ErrorProneSupport
            .receiverOf(invocationTree)
            .flatMap(ErrorProneSupport.symbolOf)
            .filter(trackedParameters.contains)
            .filter(_ => ErrorProneSupport.parameterMutatorNames.contains(ErrorProneSupport.methodName(invocationTree)))
            .foreach { parameterSymbol =>
              state.reportMatch(
                buildDescription(invocationTree)
                  .setMessage(
                    s"parameter '${parameterSymbol.getSimpleName}' is mutated via '${ErrorProneSupport.methodName(invocationTree)}(...)'"
                  )
                  .build()
              )
            }
          super.visitMethodInvocation(invocationTree, unused)
      .scan(new TreePath(state.getPath, tree.getBody), ())

      Description.NO_MATCH
    end if
  end matchMethod
end NoParameterMutation

@BugPattern(
  name = "NO_BOOLEAN_FLAG_STATE",
  summary = "Mutable boolean locals should not act as state flags across branches or loops",
  explanation =
    "Flag boolean locals that are mutated inside control-flow branches/loops and then read later for return or further control flow.",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "ADT")
)
class NoBooleanFlagState extends BugChecker with BugChecker.MethodTreeMatcher:
  override def matchMethod(tree: MethodTree, state: VisitorState): Description =
    if tree.getBody == null then Description.NO_MATCH
    else
      val booleanFlags = collectBooleanFlags(tree, state)
      if booleanFlags.isEmpty then Description.NO_MATCH
      else
        val firstMutationBySymbol = collectBooleanFlagMutations(tree, state, booleanFlags)
        val laterReads            = collectBooleanFlagReads(tree, state, firstMutationBySymbol)

        booleanFlags.values
          .filter(info => firstMutationBySymbol.contains(info.symbol))
          .filter(info => laterReads.contains(info.symbol))
          .foreach { info =>
            state.reportMatch(
              buildDescription(info.declaration)
                .setMessage(
                  s"boolean local '${info.symbol.getSimpleName}' is used as mutable control-flow state; prefer an ADT or expression result"
                )
                .build()
            )
          }

        Description.NO_MATCH

  private def collectBooleanFlags(tree: MethodTree, state: VisitorState): Map[VarSymbol, BooleanFlagInfo] =
    val flags = mutable.LinkedHashMap.empty[VarSymbol, BooleanFlagInfo]

    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        ErrorProneSupport
          .symbolOf(variableTree)
          .filter(_ => ErrorProneSupport.isBooleanType(variableTree))
          .foreach { symbol =>
            flags += symbol -> BooleanFlagInfo(symbol, variableTree, ErrorProneSupport.startPosition(variableTree))
          }
        super.visitVariable(variableTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    flags.toMap

  private def collectBooleanFlagMutations(
      tree: MethodTree,
      state: VisitorState,
      booleanFlags: Map[VarSymbol, BooleanFlagInfo]
  ): Map[VarSymbol, Int] =
    val mutations = mutable.Map.empty[VarSymbol, Int]

    new TreePathScanner[Unit, Unit]:
      override def visitAssignment(assignmentTree: AssignmentTree, unused: Unit): Unit =
        ErrorProneSupport
          .symbolOf(assignmentTree.getVariable)
          .filter(booleanFlags.contains)
          .filter(_ => ErrorProneSupport.isInsideBranchOrLoop(getCurrentPath))
          .foreach { symbol =>
            val start = ErrorProneSupport.startPosition(assignmentTree)
            mutations.update(
              symbol,
              Maybe.fromOption(mutations.get(symbol)).map(existing => math.min(existing, start)).getOrElse(start)
            )
          }
        super.visitAssignment(assignmentTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    mutations.toMap
  end collectBooleanFlagMutations

  private def collectBooleanFlagReads(
      tree: MethodTree,
      state: VisitorState,
      firstMutationBySymbol: Map[VarSymbol, Int]
  ): Set[VarSymbol] =
    val hits = mutable.Set.empty[VarSymbol]

    new TreePathScanner[Unit, Unit]:
      override def visitIf(ifTree: IfTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(
          new TreePath(getCurrentPath, ifTree.getCondition),
          firstMutationBySymbol
        )
        super.visitIf(ifTree, unused)

      override def visitWhileLoop(whileLoopTree: WhileLoopTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(
          new TreePath(getCurrentPath, whileLoopTree.getCondition),
          firstMutationBySymbol
        )
        super.visitWhileLoop(whileLoopTree, unused)

      override def visitDoWhileLoop(doWhileLoopTree: DoWhileLoopTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(
          new TreePath(getCurrentPath, doWhileLoopTree.getCondition),
          firstMutationBySymbol
        )
        super.visitDoWhileLoop(doWhileLoopTree, unused)

      override def visitForLoop(forLoopTree: ForLoopTree, unused: Unit): Unit =
        Maybe(forLoopTree.getCondition).foreach { condition =>
          hits ++= ErrorProneSupport.collectIdentifierReads(
            new TreePath(getCurrentPath, condition),
            firstMutationBySymbol
          )
        }
        super.visitForLoop(forLoopTree, unused)

      override def visitConditionalExpression(
          conditionalExpressionTree: ConditionalExpressionTree,
          unused: Unit
      ): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(
          new TreePath(getCurrentPath, conditionalExpressionTree.getCondition),
          firstMutationBySymbol
        )
        super.visitConditionalExpression(conditionalExpressionTree, unused)

      override def visitReturn(returnTree: ReturnTree, unused: Unit): Unit =
        Maybe(returnTree.getExpression).foreach { expression =>
          hits ++= ErrorProneSupport.collectIdentifierReads(
            new TreePath(getCurrentPath, expression),
            firstMutationBySymbol
          )
        }
        super.visitReturn(returnTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    hits.toSet
  end collectBooleanFlagReads
end NoBooleanFlagState

@BugPattern(
  name = "NO_MUTABLE_ACCUMULATOR",
  summary = "Mutable accumulators built across loops should be replaced with stream collection/reduction",
  explanation =
    "Flag mutable collection/map/set locals declared before loops, mutated inside loops, and then consumed afterward.",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "COLLECTIONS")
)
class NoMutableAccumulator extends BugChecker with BugChecker.MethodTreeMatcher:
  override def matchMethod(tree: MethodTree, state: VisitorState): Description =
    if tree.getBody == null then Description.NO_MATCH
    else
      val accumulators = collectMutableAccumulators(tree, state)
      if accumulators.isEmpty then Description.NO_MATCH
      else
        val lastMutationBySymbol = collectAccumulatorMutations(tree, state, accumulators)
        val consumedAfterLoop    = collectAccumulatorReads(tree, state, lastMutationBySymbol)

        accumulators.values
          .filter(info => lastMutationBySymbol.contains(info.symbol))
          .filter(info => consumedAfterLoop.contains(info.symbol))
          .foreach { info =>
            state.reportMatch(
              buildDescription(info.declaration)
                .setMessage(
                  s"mutable accumulator '${info.symbol.getSimpleName}' is built by loop mutation and consumed later; prefer stream collect/reduce"
                )
                .build()
            )
          }

        Description.NO_MATCH

  private def collectMutableAccumulators(
      tree: MethodTree,
      state: VisitorState
  ): Map[VarSymbol, MutableAccumulatorInfo] =
    val accumulators = mutable.LinkedHashMap.empty[VarSymbol, MutableAccumulatorInfo]

    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        ErrorProneSupport
          .symbolOf(variableTree)
          .filter(_ => ErrorProneSupport.looksMutableAccumulator(variableTree))
          .foreach { symbol =>
            accumulators += symbol -> MutableAccumulatorInfo(
              symbol,
              variableTree,
              ErrorProneSupport.startPosition(variableTree)
            )
          }
        super.visitVariable(variableTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    accumulators.toMap
  end collectMutableAccumulators

  private def collectAccumulatorMutations(
      tree: MethodTree,
      state: VisitorState,
      accumulators: Map[VarSymbol, MutableAccumulatorInfo]
  ): Map[VarSymbol, Int] =
    val lastMutationBySymbol = mutable.Map.empty[VarSymbol, Int]

    new TreePathScanner[Unit, Unit]:
      override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
        ErrorProneSupport
          .receiverOf(invocationTree)
          .flatMap(ErrorProneSupport.symbolOf)
          .filter(accumulators.contains)
          .filter(_ => ErrorProneSupport.isInsideLoop(getCurrentPath))
          .filter(_ => ErrorProneSupport.accumulatorMutatorNames.contains(ErrorProneSupport.methodName(invocationTree)))
          .foreach { symbol =>
            lastMutationBySymbol.update(symbol, ErrorProneSupport.startPosition(invocationTree))
          }
        super.visitMethodInvocation(invocationTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    lastMutationBySymbol.toMap
  end collectAccumulatorMutations

  private def collectAccumulatorReads(
      tree: MethodTree,
      state: VisitorState,
      lastMutationBySymbol: Map[VarSymbol, Int]
  ): Set[VarSymbol] =
    val hits = mutable.Set.empty[VarSymbol]

    new TreePathScanner[Unit, Unit]:
      override def visitIdentifier(identifierTree: IdentifierTree, unused: Unit): Unit =
        ErrorProneSupport.symbolOf(identifierTree).foreach { symbol =>
          lastMutationBySymbol.get(symbol).foreach { lastMutationPos =>
            val readPos = ErrorProneSupport.startPosition(identifierTree)
            if readPos > lastMutationPos &&
              !ErrorProneSupport.isInsideLoop(getCurrentPath) &&
              !ErrorProneSupport.isAssignmentLeftHandSide(getCurrentPath) &&
              !ErrorProneSupport.isMutationReceiverIdentifier(getCurrentPath, ErrorProneSupport.accumulatorMutatorNames)
            then hits += symbol
          }
        }
        super.visitIdentifier(identifierTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    hits.toSet
  end collectAccumulatorReads
end NoMutableAccumulator

@BugPattern(
  name = "NO_MUTATION_ONLY_LOCAL",
  summary = "A freshly built local that is only mutated and never read or passed is dead construction",
  explanation =
    "Symbol-resolved against the enclosing method's own locals: flags a local initialized by a fresh allocation " +
      "(new expression, or a new* factory such as Maps.newHashMap) whose every occurrence in the method is the " +
      "discarded receiver of a known mutator (put/add/set/append/...), so the built object never escapes and is " +
      "never read. This is the build-then-forget shape: parameters assembled but an unrelated literal passed to the " +
      "real call. Passing the local anywhere, returning it, reading from it, or consuming a mutator's return value " +
      "counts as use; occurrences inside lambdas or nested classes count as escapes; reassigning the local " +
      "suppresses the finding because the variable may then hold a foreign object. Aliased copies (var copy = local) " +
      "are not tracked. Performance contract: two linear AST passes over the method body with O(1) symbol lookups; " +
      "no Error Prone dataflow, no type hierarchy walks, no interprocedural resolution.",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "DEAD_CODE")
)
class NoMutationOnlyLocal extends BugChecker with BugChecker.MethodTreeMatcher:
  override def matchMethod(tree: MethodTree, state: VisitorState): Description =
    if tree.getBody == null then Description.NO_MATCH
    else
      val freshLocals = collectFreshLocals(tree, state)
      if freshLocals.isEmpty then Description.NO_MATCH
      else
        val occurrences = new MutationOccurrenceTracker(freshLocals.keySet)
        occurrences.scan(new TreePath(state.getPath, tree.getBody), ())
        val deadLocals = freshLocals
          .filter { case (symbol, _) =>
            occurrences.mutationCounts.contains(symbol) && !occurrences.usedSymbols.contains(symbol)
          }
          .toList
          .sortBy { case (_, declaration) => ErrorProneSupport.startPosition(declaration) }
        deadLocals.foreach { case (symbol, declaration) =>
          state.reportMatch(
            buildDescription(declaration)
              .setMessage(
                s"local '${symbol.getSimpleName}' is built and mutated but never read or passed; " +
                  "pass it where it is consumed or remove the construction"
              )
              .build()
          )
        }
        Description.NO_MATCH
      end if

  private def collectFreshLocals(tree: MethodTree, state: VisitorState): Map[VarSymbol, VariableTree] =
    val freshLocals = mutable.Map.empty[VarSymbol, VariableTree]
    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        if isFreshAllocationLocal(variableTree) then
          ErrorProneSupport.symbolOf(variableTree).foreach(symbol => freshLocals += symbol -> variableTree)
        super.visitVariable(variableTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())
    freshLocals.toMap

  private def isFreshAllocationLocal(variableTree: VariableTree): Boolean =
    ErrorProneSupport.symbolOf(variableTree).exists(_.getKind == ElementKind.LOCAL_VARIABLE) &&
      Maybe(variableTree.getInitializer).exists {
        case _: NewClassTree                  => true
        case invocation: MethodInvocationTree => ErrorProneSupport.methodName(invocation).startsWith("new")
        case _                                => false
      }

  // Classifies every identifier occurrence of the tracked fresh locals. An occurrence is a mutation only when it is
  // the receiver of a known mutator whose invocation result is discarded; anything else (argument, return, read,
  // assignment target, lambda capture) marks the local as used, so the rule fails open on shapes it does not model.
  private final class MutationOccurrenceTracker(trackedSymbols: Set[VarSymbol]) extends TreePathScanner[Unit, Unit]:
    val mutationCounts = mutable.Map.empty[VarSymbol, Int]
    val usedSymbols    = mutable.Set.empty[VarSymbol]

    private var captureDepth = 0

    override def visitLambdaExpression(lambdaTree: LambdaExpressionTree, unused: Unit): Unit =
      captureDepth += 1
      try super.visitLambdaExpression(lambdaTree, unused)
      finally captureDepth -= 1

    override def visitClass(classTree: ClassTree, unused: Unit): Unit =
      captureDepth += 1
      try super.visitClass(classTree, unused)
      finally captureDepth -= 1

    override def visitIdentifier(identifierTree: IdentifierTree, unused: Unit): Unit =
      ErrorProneSupport.symbolOf(identifierTree).filter(trackedSymbols.contains).foreach { symbol =>
        val escapesOrIsRead = captureDepth > 0 ||
          ErrorProneSupport.isAssignmentLeftHandSide(getCurrentPath) ||
          !isDiscardedMutatorReceiver(getCurrentPath)
        if escapesOrIsRead then usedSymbols += symbol
        else mutationCounts.update(symbol, mutationCounts.getOrElse(symbol, 0) + 1)
      }
      super.visitIdentifier(identifierTree, unused)

    private def isDiscardedMutatorReceiver(path: TreePath): Boolean =
      Maybe(path.getParentPath).exists { selectPath =>
        selectPath.getLeaf match
          case select: MemberSelectTree if select.getExpression eq path.getLeaf =>
            Maybe(selectPath.getParentPath).exists { invocationPath =>
              invocationPath.getLeaf match
                case invocation: MethodInvocationTree if invocation.getMethodSelect eq select =>
                  ErrorProneSupport.accumulatorMutatorNames.contains(ErrorProneSupport.methodName(invocation)) &&
                  Maybe(invocationPath.getParentPath).exists(_.getLeaf.isInstanceOf[ExpressionStatementTree])
                case _ => false
            }
          case _ => false
      }
  end MutationOccurrenceTracker
end NoMutationOnlyLocal
