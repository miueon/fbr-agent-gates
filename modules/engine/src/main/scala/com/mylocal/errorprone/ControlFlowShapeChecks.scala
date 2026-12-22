package com.mylocal.errorprone

import com.google.errorprone.BugPattern.SeverityLevel
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.matchers.Description
import com.google.errorprone.util.ASTHelpers
import com.google.errorprone.{BugPattern, VisitorState}
import com.sun.source.tree.{ClassTree, ForLoopTree, MethodInvocationTree, MethodTree}
import com.sun.source.util.{TreePath, TreePathScanner}
import com.sun.tools.javac.code.Symbol

import javax.lang.model.element.ElementKind
import scala.collection.mutable

@BugPattern(
  name = "NO_SYSTEM_OUT_IN_PRODUCTION",
  summary = "Use Logger, not System.out/err",
  severity = SeverityLevel.WARNING,
  tags = Array("LOGGING", "LOCAL")
)
class NoSystemOutInProduction extends BugChecker with BugChecker.MethodInvocationTreeMatcher:
  override def matchMethodInvocation(tree: MethodInvocationTree, state: VisitorState): Description =
    val rendered = tree.getMethodSelect.toString
    if rendered == "System.out.println" ||
      rendered == "System.err.println" ||
      rendered == "System.out.print" ||
      rendered == "System.err.print"
    then describeMatch(tree)
    else Description.NO_MATCH

@BugPattern(
  name = "NO_IMPERATIVE_FOR_LOOPS",
  summary = "Prefer Stream pipelines over imperative for loops in non-trivial logic",
  severity = SeverityLevel.WARNING,
  tags = Array("FP", "LOCAL")
)
class NoImperativeForLoops extends BugChecker with BugChecker.ForLoopTreeMatcher:
  override def matchForLoop(tree: ForLoopTree, state: VisitorState): Description =
    describeMatch(tree)

@BugPattern(
  name = "NO_PRODUCTION_RECURSION",
  summary = "Production methods must not recurse; the JVM has no tail-call optimization",
  explanation =
    "Flag a method whose own body contains a call resolving to that same method symbol, so tail recursion with an " +
      "accumulator argument is flagged too. Symbol identity keeps overloads distinct and excludes constructor " +
      "delegation, super calls, and method references. Nested type declarations are skipped here because their " +
      "methods are matched on their own.",
  severity = SeverityLevel.ERROR,
  tags = Array("FP", "RECURSION", "LOCAL")
)
class NoProductionRecursion extends BugChecker with BugChecker.MethodTreeMatcher:
  override def matchMethod(tree: MethodTree, state: VisitorState): Description =
    val enclosingSymbol: Symbol = ASTHelpers.getSymbol(tree)
    if tree.getBody == null || enclosingSymbol == null || enclosingSymbol.getKind != ElementKind.METHOD then
      Description.NO_MATCH
    else
      selfCalls(tree, state, enclosingSymbol).foreach { selfCall =>
        state.reportMatch(
          buildDescription(selfCall)
            .setMessage(recursionMessage(enclosingSymbol.getSimpleName.toString))
            .build()
        )
      }
      Description.NO_MATCH

  private def selfCalls(tree: MethodTree, state: VisitorState, enclosingSymbol: Symbol): Seq[MethodInvocationTree] =
    val collected = mutable.ArrayBuffer.empty[MethodInvocationTree]
    new TreePathScanner[Unit, Unit]:
      override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
        if ASTHelpers.getSymbol(invocationTree) == enclosingSymbol then collected += invocationTree
        super.visitMethodInvocation(invocationTree, unused)

      override def visitClass(classTree: ClassTree, unused: Unit): Unit = ()
    .scan(new TreePath(state.getPath, tree.getBody), ())
    collected.toSeq

  private def recursionMessage(calledMethodName: String): String =
    s"production recursion: '$calledMethodName' calls itself, tail recursion included; the JVM has no tail-call " +
      "optimization, so this grows the stack instead of iterating. Rewrite in this order: (1) Stream transformations " +
      "(map/filter/flatMap); (2) reduce/collect for folds; (3) Stream.iterate for recurrence or state progression; " +
      "(4) IntStream for bounded indexed iteration; (5) a conventional loop only when the Stream form would obscure " +
      "genuinely sequential/effectful control flow. Stream.iterate, reduce, collect, map, flatMap and IntStream are " +
      "legitimate: the recursion is the defect, not the streams."
end NoProductionRecursion
