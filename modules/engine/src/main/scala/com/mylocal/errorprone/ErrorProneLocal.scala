package com.mylocal.errorprone

import com.google.errorprone.BugPattern
import com.google.errorprone.BugPattern.SeverityLevel
import com.google.errorprone.ErrorProneJavaCompiler
import com.google.errorprone.VisitorState
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.matchers.Description
import com.google.errorprone.scanner.ScannerSupplier
import com.google.errorprone.util.ASTHelpers
import com.mylocal.tooling.ExternalClasspathResolver
import com.mylocal.tooling.LintFinding
import com.mylocal.tooling.RepoMetadata
import com.mylocal.tooling.RepoModule
import com.mylocal.tooling.RuleFilter
import com.mylocal.tooling.ScanCliOptions
import com.mylocal.tooling.ScanReport
import com.sun.source.tree.AssignmentTree
import com.sun.source.tree.ClassTree
import com.sun.source.tree.CompoundAssignmentTree
import com.sun.source.tree.ConditionalExpressionTree
import com.sun.source.tree.DoWhileLoopTree
import com.sun.source.tree.EnhancedForLoopTree
import com.sun.source.tree.ExpressionStatementTree
import com.sun.source.tree.ExpressionTree
import com.sun.source.tree.ForLoopTree
import com.sun.source.tree.IdentifierTree
import com.sun.source.tree.IfTree
import com.sun.source.tree.LambdaExpressionTree
import com.sun.source.tree.MemberSelectTree
import com.sun.source.tree.MethodInvocationTree
import com.sun.source.tree.MethodTree
import com.sun.source.tree.NewClassTree
import com.sun.source.tree.ReturnTree
import com.sun.source.tree.Tree
import com.sun.source.tree.UnaryTree
import com.sun.source.tree.VariableTree
import com.sun.source.tree.WhileLoopTree
import com.sun.source.util.TreePath
import com.sun.source.util.TreePathScanner
import com.sun.tools.javac.code.Symbol
import com.sun.tools.javac.code.Symbol.MethodSymbol
import com.sun.tools.javac.code.Symbol.VarSymbol
import com.sun.tools.javac.code.Type
import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import java.util.Locale
import javax.lang.model.element.Element
import javax.lang.model.element.ElementKind
import javax.lang.model.element.Modifier
import javax.lang.model.element.PackageElement
import javax.lang.model.element.TypeElement
import javax.lang.model.`type`.DeclaredType
import javax.tools.Diagnostic
import javax.tools.DiagnosticCollector
import javax.tools.JavaFileObject
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Try

private final case class ErrorProneRuleDef(
  displayId: String,
  bugPatternName: String,
  aliases: Set[String],
  checkerClass: Class[? <: BugChecker],
  description: String
)

private final case class BooleanFlagInfo(
  symbol: VarSymbol,
  declaration: VariableTree,
  declarationPos: Int
)

private final case class MutableAccumulatorInfo(
  symbol: VarSymbol,
  declaration: VariableTree,
  declarationPos: Int
)

private object ErrorProneSupport:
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

  def symbolOf(tree: Tree): Option[VarSymbol] =
    Option(ASTHelpers.getSymbol(tree)).collect { case symbol: VarSymbol => symbol }

  def startPosition(tree: Tree): Int =
    ASTHelpers.getStartPosition(tree)

  def receiverOf(invocation: MethodInvocationTree): Option[ExpressionTree] =
    invocation.getMethodSelect match
      case memberSelect: MemberSelectTree =>
        Option(memberSelect.getExpression)
      case _ =>
        None

  def methodName(invocation: MethodInvocationTree): String =
    invocation.getMethodSelect match
      case memberSelect: MemberSelectTree => memberSelect.getIdentifier.toString
      case other => other.toString

  def isBooleanType(variableTree: VariableTree): Boolean =
    Option(ASTHelpers.getType(variableTree)).exists { declaredType =>
      val typeName = declaredType.toString
      typeName == "boolean" || typeName == "java.lang.Boolean"
    }

  def isInsideBranchOrLoop(path: TreePath): Boolean =
    ancestorExists(path) {
      case _: IfTree | _: ForLoopTree | _: EnhancedForLoopTree | _: WhileLoopTree | _: DoWhileLoopTree => true
      case _ => false
    }

  def isInsideLoop(path: TreePath): Boolean =
    ancestorExists(path) {
      case _: ForLoopTree | _: EnhancedForLoopTree | _: WhileLoopTree | _: DoWhileLoopTree => true
      case _ => false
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
    Option(variableTree.getInitializer).exists { initializer =>
      val initializerTypeName = Option(ASTHelpers.getType(initializer)).map(typeName => rawTypeName(typeName.toString))
      val declaredTypeName = Option(ASTHelpers.getType(variableTree)).map(typeName => rawTypeName(typeName.toString))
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
    Option(path.getParentPath).exists { parentPath =>
      parentPath.getLeaf match
        case memberSelect: MemberSelectTree if memberSelect.getExpression eq path.getLeaf =>
          Option(parentPath.getParentPath).exists { grandParentPath =>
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
    Option(path.getParentPath).exists { parentPath =>
      parentPath.getLeaf match
        case assignment: AssignmentTree =>
          assignment.getVariable eq path.getLeaf
        case compoundAssignment: CompoundAssignmentTree =>
          compoundAssignment.getVariable eq path.getLeaf
        case _ =>
          false
    }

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
       rendered == "System.err.print" then
      describeMatch(tree)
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
    val trackedParameters = tree.getParameters.asScala.toSeq.flatMap(parameter => ErrorProneSupport.symbolOf(parameter)).toSet
    if trackedParameters.isEmpty || tree.getBody == null then Description.NO_MATCH
    else
      new TreePathScanner[Unit, Unit]:
        override def visitAssignment(assignmentTree: AssignmentTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(assignmentTree.getVariable).filter(trackedParameters.contains).foreach { parameterSymbol =>
            state.reportMatch(
              buildDescription(assignmentTree)
                .setMessage(s"parameter '${parameterSymbol.getSimpleName}' is reassigned; bind a new local instead")
                .build()
            )
          }
          super.visitAssignment(assignmentTree, unused)

        override def visitCompoundAssignment(compoundAssignmentTree: CompoundAssignmentTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(compoundAssignmentTree.getVariable).filter(trackedParameters.contains).foreach { parameterSymbol =>
            state.reportMatch(
              buildDescription(compoundAssignmentTree)
                .setMessage(s"parameter '${parameterSymbol.getSimpleName}' is mutated with a compound assignment")
                .build()
            )
          }
          super.visitCompoundAssignment(compoundAssignmentTree, unused)

        override def visitUnary(unaryTree: UnaryTree, unused: Unit): Unit =
          ErrorProneSupport.symbolOf(unaryTree.getExpression).filter(trackedParameters.contains).foreach { parameterSymbol =>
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
          ErrorProneSupport.receiverOf(invocationTree)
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
        val laterReads = collectBooleanFlagReads(tree, state, firstMutationBySymbol)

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
        ErrorProneSupport.symbolOf(variableTree)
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
        ErrorProneSupport.symbolOf(assignmentTree.getVariable)
          .filter(booleanFlags.contains)
          .filter(_ => ErrorProneSupport.isInsideBranchOrLoop(getCurrentPath))
          .foreach { symbol =>
            mutations.updateWith(symbol) {
              case Some(existing) => Some(math.min(existing, ErrorProneSupport.startPosition(assignmentTree)))
              case None => Some(ErrorProneSupport.startPosition(assignmentTree))
            }
          }
        super.visitAssignment(assignmentTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    mutations.toMap

  private def collectBooleanFlagReads(
    tree: MethodTree,
    state: VisitorState,
    firstMutationBySymbol: Map[VarSymbol, Int]
  ): Set[VarSymbol] =
    val hits = mutable.Set.empty[VarSymbol]

    new TreePathScanner[Unit, Unit]:
      override def visitIf(ifTree: IfTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(new TreePath(getCurrentPath, ifTree.getCondition), firstMutationBySymbol)
        super.visitIf(ifTree, unused)

      override def visitWhileLoop(whileLoopTree: WhileLoopTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(new TreePath(getCurrentPath, whileLoopTree.getCondition), firstMutationBySymbol)
        super.visitWhileLoop(whileLoopTree, unused)

      override def visitDoWhileLoop(doWhileLoopTree: DoWhileLoopTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(new TreePath(getCurrentPath, doWhileLoopTree.getCondition), firstMutationBySymbol)
        super.visitDoWhileLoop(doWhileLoopTree, unused)

      override def visitForLoop(forLoopTree: ForLoopTree, unused: Unit): Unit =
        Option(forLoopTree.getCondition).foreach { condition =>
          hits ++= ErrorProneSupport.collectIdentifierReads(new TreePath(getCurrentPath, condition), firstMutationBySymbol)
        }
        super.visitForLoop(forLoopTree, unused)

      override def visitConditionalExpression(conditionalExpressionTree: ConditionalExpressionTree, unused: Unit): Unit =
        hits ++= ErrorProneSupport.collectIdentifierReads(
          new TreePath(getCurrentPath, conditionalExpressionTree.getCondition),
          firstMutationBySymbol
        )
        super.visitConditionalExpression(conditionalExpressionTree, unused)

      override def visitReturn(returnTree: ReturnTree, unused: Unit): Unit =
        Option(returnTree.getExpression).foreach { expression =>
          hits ++= ErrorProneSupport.collectIdentifierReads(new TreePath(getCurrentPath, expression), firstMutationBySymbol)
        }
        super.visitReturn(returnTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    hits.toSet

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
        val consumedAfterLoop = collectAccumulatorReads(tree, state, lastMutationBySymbol)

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

  private def collectMutableAccumulators(tree: MethodTree, state: VisitorState): Map[VarSymbol, MutableAccumulatorInfo] =
    val accumulators = mutable.LinkedHashMap.empty[VarSymbol, MutableAccumulatorInfo]

    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        ErrorProneSupport.symbolOf(variableTree)
          .filter(_ => ErrorProneSupport.looksMutableAccumulator(variableTree))
          .foreach { symbol =>
            accumulators += symbol -> MutableAccumulatorInfo(symbol, variableTree, ErrorProneSupport.startPosition(variableTree))
          }
        super.visitVariable(variableTree, unused)
    .scan(new TreePath(state.getPath, tree.getBody), ())

    accumulators.toMap

  private def collectAccumulatorMutations(
    tree: MethodTree,
    state: VisitorState,
    accumulators: Map[VarSymbol, MutableAccumulatorInfo]
  ): Map[VarSymbol, Int] =
    val lastMutationBySymbol = mutable.Map.empty[VarSymbol, Int]

    new TreePathScanner[Unit, Unit]:
      override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
        ErrorProneSupport.receiverOf(invocationTree)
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

object OwnedException:
  private val throwableName = "java.lang.Throwable"
  private val errorCodeName = "core.framework.log.ErrorCode"
  private val responseStatusName = "core.framework.api.web.service.ResponseStatus"
  private val foreignModulePattern = """(^|/)(library|client)/""".r

  def sourcePath(state: VisitorState): String =
    Option(state.getPath)
      .map(path => path.getCompilationUnit.getSourceFile.toUri.getPath.replace('\\', '/'))
      .getOrElse("")

  def isForeignModule(state: VisitorState): Boolean =
    foreignModulePattern.findFirstIn(sourcePath(state)).isDefined

  private def qualifiedName(element: Element): String =
    element match
      case typeElement: TypeElement => typeElement.getQualifiedName.toString
      case other => other.toString

  private def supertypeElements(element: Element): List[Element] =
    val visited = mutable.Set.empty[String]
    val pending = mutable.Queue.empty[Element]
    val found = mutable.ArrayBuffer.empty[Element]
    pending.enqueue(element)
    while pending.nonEmpty do
      val current = pending.dequeue()
      if visited.add(qualifiedName(current)) then
        found += current
        current match
          case typeElement: TypeElement =>
            Option(typeElement.getSuperclass).collect { case declared: DeclaredType => declared.asElement }.foreach(pending.enqueue)
            typeElement.getInterfaces.asScala.foreach {
              case declared: DeclaredType => pending.enqueue(declared.asElement)
              case _ => ()
            }
          case _ => ()
    found.toList

  private def closureDeclares(element: Element, annotationName: String): Boolean =
    supertypeElements(element).exists { current =>
      current.getAnnotationMirrors.asScala.exists { mirror =>
        Option(mirror.getAnnotationType).map(_.asElement).exists(annotationElement => qualifiedName(annotationElement) == annotationName)
      }
    }

  private def closureContains(element: Element, typeName: String): Boolean =
    supertypeElements(element).exists(qualifiedName(_) == typeName)

  def isThrowableSubtype(element: Element): Boolean =
    closureContains(element, throwableName)

  def implementsErrorCode(element: Element): Boolean =
    closureContains(element, errorCodeName)

  def hasResponseStatusMarker(element: Element): Boolean =
    closureDeclares(element, responseStatusName)

  def packageName(element: Element): String =
    var current: Option[Element] = Option(element)
    var resolved = Option.empty[String]
    while current.isDefined && resolved.isEmpty do
      val item = current.get
      if item.getKind == ElementKind.PACKAGE then
        resolved = item match
          case packageElement: PackageElement => Some(packageElement.getQualifiedName.toString)
          case other => Some(other.toString)
      else current = Option(item.getEnclosingElement)
    resolved.getOrElse("")

  def inExceptionPackage(element: Element): Boolean =
    packageName(element).split('.').contains("exception")

  def isOwnedException(element: Element, state: VisitorState): Boolean =
    element != null &&
      !isForeignModule(state) &&
      isThrowableSubtype(element) &&
      (hasResponseStatusMarker(element) || inExceptionPackage(element))

@BugPattern(
  name = "NO_MISPLACED_OWNED_EXCEPTION",
  summary = "Owned production exceptions must live under an exception package",
  explanation =
    "Flags a class that resolves to a Throwable subtype and is owned by an FBR module (not a library or " +
    "client wrapper) when its package is not an exception package. Ownership is recognised by the core-ng " +
    "@ResponseStatus marker on the class or its supertypes, or by an existing exception package, never by the " +
    "class name suffix. Library modules and client packages stay exempt so foreign wrapper exceptions are not " +
    "forced to relocate.",
  severity = SeverityLevel.ERROR,
  tags = Array("ARCH", "EXCEPTION", "LOCAL")
)
class NoMisplacedOwnedException extends BugChecker with BugChecker.ClassTreeMatcher:
  override def matchClass(tree: ClassTree, state: VisitorState): Description =
    val exceptionClass: Element = ASTHelpers.getSymbol(tree)
    if OwnedException.isOwnedException(exceptionClass, state) && !OwnedException.inExceptionPackage(exceptionClass) then
      buildDescription(tree)
        .setMessage(
          s"owned exception '${exceptionClass.getSimpleName}' declares FBR error semantics but lives in package " +
            s"'${OwnedException.packageName(exceptionClass)}'; move it under " +
            "...exception so error contract and placement stay together"
        )
        .build()
    else Description.NO_MATCH

@BugPattern(
  name = "NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE",
  summary = "Owned production exceptions must implement the core-ng ErrorCode contract",
  explanation =
    "Flags a class resolving to a Throwable subtype that is owned by an FBR module or already lives in an " +
    "exception package when its resolved supertype closure does not include core.framework.log.ErrorCode. " +
    "Inheritance is resolved, so a subclass of an ErrorCode-implementing exception passes. The obligation is " +
    "deliberately tied to ownership rather than placement, so relocating a misplaced exception cannot escape it.",
  severity = SeverityLevel.ERROR,
  tags = Array("ARCH", "EXCEPTION", "LOCAL")
)
class NoOwnedExceptionWithoutErrorCode extends BugChecker with BugChecker.ClassTreeMatcher:
  override def matchClass(tree: ClassTree, state: VisitorState): Description =
    val exceptionClass: Element = ASTHelpers.getSymbol(tree)
    if OwnedException.isOwnedException(exceptionClass, state) && !OwnedException.implementsErrorCode(exceptionClass) then
      buildDescription(tree)
        .setMessage(
          s"owned exception '${exceptionClass.getSimpleName}' does not implement core.framework.log.ErrorCode; " +
            "declare errorCode() (or extend an exception that does) so the failure carries a stable code"
        )
        .build()
    else Description.NO_MATCH

@BugPattern(
  name = "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
  summary = "@NotNull fields must be assigned before reaching a core-ng validation boundary",
  explanation =
    "core-ng runs Validator at several boundaries: MessagePublisher.publish, Repository full-update ops " +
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
  private val publisherTypeName = "core.framework.kafka.MessagePublisher"
  private val repositoryTypeName = "core.framework.db.Repository"
  private val mongoCollectionTypeName = "core.framework.mongo.MongoCollection"
  private val notNullAnnotation = "core.framework.api.validate.NotNull"
  private val webServiceVerbAnnotations =
    Set("GET", "POST", "PUT", "DELETE", "PATCH").map(verb => s"core.framework.api.web.service.$verb")

  private val repositoryFullUpdateMethods = Set("insert", "insertIgnore", "upsert", "update")
  private val mongoEntityMethods = Set("insert", "replace")
  private val maxInterproceduralDepth = 3

  override def matchMethodInvocation(tree: MethodInvocationTree, state: VisitorState): Description =
    methodInvocationSinks(tree, state).foreach(reportUncovered(state, tree, _))
    Description.NO_MATCH

  override def matchReturn(tree: ReturnTree, state: VisitorState): Description =
    (for
      returnedExpression <- Option(tree.getExpression)
      sink <- returnSink(state, returnedExpression)
    yield reportUncovered(state, tree, sink)).getOrElse(())
    Description.NO_MATCH

  private def methodInvocationSinks(tree: MethodInvocationTree, state: VisitorState): Seq[ResolvedSink] =
    publishSink(tree, state)
      .orElse(repositorySink(tree, state))
      .orElse(mongoSink(tree, state))
      .map(Seq(_))
      .getOrElse(wsClientRequestSinks(tree, state))

  private def publishSink(tree: MethodInvocationTree, state: VisitorState): Option[ResolvedSink] =
    Option.when(ErrorProneSupport.methodName(tree) == "publish" && receiverIsSubtypeOf(tree, state, publisherTypeName))(
      lastArgumentSink(state, tree)
    ).flatten

  private def repositorySink(tree: MethodInvocationTree, state: VisitorState): Option[ResolvedSink] =
    Option.when(
      repositoryFullUpdateMethods.contains(ErrorProneSupport.methodName(tree)) &&
        receiverIsSubtypeOf(tree, state, repositoryTypeName)
    )(firstArgumentSink(state, tree)).flatten

  private def mongoSink(tree: MethodInvocationTree, state: VisitorState): Option[ResolvedSink] =
    Option.when(
      mongoEntityMethods.contains(ErrorProneSupport.methodName(tree)) &&
        receiverIsSubtypeOf(tree, state, mongoCollectionTypeName)
    )(firstArgumentSink(state, tree)).flatten

  private def wsClientRequestSinks(tree: MethodInvocationTree, state: VisitorState): Seq[ResolvedSink] =
    Option.when(invokedMethodIsWebServiceClient(tree, state))(
      tree.getArguments.asScala.toSeq.flatMap(argumentSink(state, _))
    ).getOrElse(Nil)

  private def returnSink(state: VisitorState, returnedExpression: ExpressionTree): Option[ResolvedSink] =
    Option.when(enclosingMethodIsWebServiceHandler(state))(argumentSink(state, returnedExpression)).flatten

  private def argumentSink(state: VisitorState, argument: ExpressionTree): Option[ResolvedSink] =
    Option(ASTHelpers.getType(argument)).flatMap { dtoType =>
      if notNullFields(dtoType, state).isEmpty then None
      else resolveScope(state, argument, dtoType).map { case (scope, tracked) =>
        ResolvedSink(dtoType, argument, scope, tracked)
      }
    }

  private def lastArgumentSink(state: VisitorState, tree: MethodInvocationTree): Option[ResolvedSink] =
    tree.getArguments.asScala.lastOption.flatMap(argumentSink(state, _))

  private def firstArgumentSink(state: VisitorState, tree: MethodInvocationTree): Option[ResolvedSink] =
    tree.getArguments.asScala.headOption.flatMap(argumentSink(state, _))

  private def reportUncovered(state: VisitorState, highlight: Tree, sink: ResolvedSink): Unit =
    val required = notNullFields(sink.dtoType, state)
    val (covered, hadUnresolvedEscape) = (sink.scope, sink.tracked) match
      case (Some(scope), Some(tracked)) => assignedFields(state, scope, tracked)
      case _                            => (Set.empty[String], false)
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

  private def receiverIsSubtypeOf(tree: MethodInvocationTree, state: VisitorState, qualifiedName: String): Boolean =
    receiverTypeOf(tree).exists { receiverType =>
      Option(state.getTypeFromString(qualifiedName)).exists(supertype => ASTHelpers.isSubtype(receiverType, supertype, state))
    }

  private def receiverTypeOf(tree: MethodInvocationTree): Option[Type] =
    ErrorProneSupport.receiverOf(tree).flatMap(expression => Option(ASTHelpers.getType(expression)))

  private def invokedMethodIsWebServiceClient(tree: MethodInvocationTree, state: VisitorState): Boolean =
    methodHasWebServiceVerbAnnotation(ASTHelpers.getSymbol(tree), state)

  private def enclosingMethodIsWebServiceHandler(state: VisitorState): Boolean =
    enclosingMethod(state).flatMap(methodTree => Option(ASTHelpers.getSymbol(methodTree))).exists(methodHasWebServiceVerbAnnotation(_, state))

  private def methodHasWebServiceVerbAnnotation(symbol: Symbol, state: VisitorState): Boolean =
    symbol != null &&
      (hasAnyWebServiceVerbAnnotation(symbol, state) ||
        ASTHelpers.findSuperMethods(symbol.asInstanceOf[MethodSymbol], state.getTypes).asScala
          .exists(hasAnyWebServiceVerbAnnotation(_, state)))

  private def hasAnyWebServiceVerbAnnotation(symbol: Symbol, state: VisitorState): Boolean =
    webServiceVerbAnnotations.exists(annotation => ASTHelpers.hasAnnotation(symbol, annotation, state))

  private final case class ResolvedSink(
    dtoType: Type,
    highlight: Tree,
    scope: Option[Tree],
    tracked: Option[VarSymbol]
  )

  private def resolveScope(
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

  private def resolveLocalScope(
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

  private def localInitializer(state: VisitorState, scopeTree: Tree, tracked: VarSymbol): Option[ExpressionTree] =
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

  private def resolveBuilderScope(
    state: VisitorState,
    invocation: MethodInvocationTree,
    dtoType: Type
  ): Option[(Option[Tree], Option[VarSymbol])] =
    Option(ASTHelpers.getSymbol(invocation)).collect { case methodSymbol: MethodSymbol => methodSymbol }.flatMap { builderSymbol =>
      if !builderSymbol.getModifiers.contains(Modifier.PRIVATE) then None
      else
        enclosingClass(state).flatMap(findMemberMethod(_, builderSymbol)).filter(_.getBody != null).flatMap { builderTree =>
          Option(TreePath.getPath(state.getPath.getCompilationUnit, builderTree.getBody))
            .flatMap(dtoLocals(state, _, dtoType).headOption)
            .map(tracked => (Some(builderTree.getBody), Some(tracked)))
        }
    }

  private def dtoLocals(state: VisitorState, scopePath: TreePath, dtoType: Type): Seq[VarSymbol] =
    val hits = mutable.ListBuffer.empty[VarSymbol]
    new TreePathScanner[Unit, Unit]:
      override def visitVariable(variableTree: VariableTree, unused: Unit): Unit =
        Option(variableTree.getInitializer).collect { case creation: NewClassTree => creation }.foreach { creation =>
          if sameDtoType(state, creation, dtoType) then ErrorProneSupport.symbolOf(variableTree).foreach(hits += _)
        }
        super.visitVariable(variableTree, unused)
    .scan(scopePath, ())
    hits.toSeq

  private def assignedFields(state: VisitorState, scopeTree: Tree, tracked: VarSymbol): (Set[String], Boolean) =
    traceAssignedFields(state, scopeTree, Set(tracked), depth = 0, Set.empty)

  // Returns the fields assigned to any tracked symbol within scope plus whether the tracked value
  // escapes into a callee the checker cannot resolve (non-private or cross-class helper, or depth
  // exhausted). An unresolved escape means coverage cannot be proven, so the caller must skip
  // flagging to stay sound instead of reporting a false positive.
  private def traceAssignedFields(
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
        val escapes = mutable.ListBuffer.empty[(MethodSymbol, Int)]
        new TreePathScanner[Unit, Unit]:
          override def visitAssignment(assignmentTree: AssignmentTree, unused: Unit): Unit =
            assignmentTree.getVariable match
              case memberSelect: MemberSelectTree =>
                if trackedSymbols.exists(symbol => ErrorProneSupport.symbolOf(memberSelect.getExpression).contains(symbol)) then
                  directFields += memberSelect.getIdentifier.toString
              case _ => ()
            super.visitAssignment(assignmentTree, unused)
          override def visitMethodInvocation(invocationTree: MethodInvocationTree, unused: Unit): Unit =
            Option(ASTHelpers.getSymbol(invocationTree)).collect { case methodSymbol: MethodSymbol => methodSymbol }.foreach { methodSymbol =>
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
                case None                      => (accumulated._1, true)
                case Some((fields, unresolved)) => (accumulated._1 ++ fields, accumulated._2 || unresolved)
            }
        (directFields.toSet ++ calleeFields, calleeUnresolved)

  private def calleeAssignedFields(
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
                    Some(traceAssignedFields(state, calleeTree.getBody, trackedSymbols + parameterSymbol, depth + 1, visitedCallees + calleeSymbol))
                  case _ => None

  private def notNullFields(dtoType: Type, state: VisitorState): Set[String] =
    Option(dtoType.asElement) match
      case None =>
        Set.empty
      case Some(element) =>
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

  private def sameDtoType(state: VisitorState, creation: NewClassTree, dtoType: Type): Boolean =
    Option(ASTHelpers.getType(creation)).exists(creationType => ASTHelpers.isSameType(creationType, dtoType, state))

  private def simpleDtoName(dtoType: Type): String =
    Option(dtoType.asElement).map(_.getSimpleName.toString).getOrElse(dtoType.toString)

  private def enclosingMethodBody(state: VisitorState): Option[Tree] =
    enclosingMethod(state).filter(_.getBody != null).map(_.getBody)

  private def enclosingMethod(state: VisitorState): Option[MethodTree] =
    Iterator
      .iterate(state.getPath)(_.getParentPath)
      .takeWhile(_ != null)
      .map(_.getLeaf)
      .collectFirst { case methodTree: MethodTree => methodTree }

  private def enclosingClass(state: VisitorState): Option[ClassTree] =
    Iterator
      .iterate(state.getPath)(_.getParentPath)
      .takeWhile(_ != null)
      .map(_.getLeaf)
      .collectFirst { case classTree: ClassTree => classTree }

  private def findMemberMethod(classTree: ClassTree, symbol: MethodSymbol): Option[MethodTree] =
    classTree.getMembers.asScala.collectFirst {
      case methodTree: MethodTree if ASTHelpers.getSymbol(methodTree) == symbol => methodTree
    }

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
      Option(variableTree.getInitializer).exists {
        case _: NewClassTree => true
        case invocation: MethodInvocationTree => ErrorProneSupport.methodName(invocation).startsWith("new")
        case _ => false
      }

  // Classifies every identifier occurrence of the tracked fresh locals. An occurrence is a mutation only when it is
  // the receiver of a known mutator whose invocation result is discarded; anything else (argument, return, read,
  // assignment target, lambda capture) marks the local as used, so the rule fails open on shapes it does not model.
  private final class MutationOccurrenceTracker(trackedSymbols: Set[VarSymbol]) extends TreePathScanner[Unit, Unit]:
    val mutationCounts = mutable.Map.empty[VarSymbol, Int]
    val usedSymbols = mutable.Set.empty[VarSymbol]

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
      Option(path.getParentPath).exists { selectPath =>
        selectPath.getLeaf match
          case select: MemberSelectTree if select.getExpression eq path.getLeaf =>
            Option(selectPath.getParentPath).exists { invocationPath =>
              invocationPath.getLeaf match
                case invocation: MethodInvocationTree if invocation.getMethodSelect eq select =>
                  ErrorProneSupport.accumulatorMutatorNames.contains(ErrorProneSupport.methodName(invocation)) &&
                    Option(invocationPath.getParentPath).exists(_.getLeaf.isInstanceOf[ExpressionStatementTree])
                case _ => false
            }
          case _ => false
      }

object ErrorProneLauncher:
  def main(args: Array[String]): Unit =
    println("""
      |Error Prone local semantic scan
      |
      |Primary entrypoint:
      |  ./tools/error-prone-scan.sc [--module <gradle-module>] [--rules <rule1,rule2>] <File.java> [<File2.java> ...]
      |
      |Implemented semantic FP rules:
      |  - no-parameter-mutation
      |  - no-boolean-flag-state
      |  - no-mutable-accumulator
      |  - no-production-recursion
      |  - no-notnull-field-unassigned-before-validation
      |  - no-mutation-only-local
      |
      |Implemented architecture rules:
      |  - no-misplaced-owned-exception
      |  - no-owned-exception-without-errorcode
      |
      |This runner infers repo module metadata from Gradle files and supports one module per scan in v1.
      |""".stripMargin)

enum ErrorProneResult:
  case Help(lines: List[String])
  case Usage(lines: List[String])
  case Completed(report: ScanReport)
  case Incomplete(diagnostics: List[String])

object ErrorProneScan:
  private val ruleCatalog = Seq(
    ErrorProneRuleDef(
      displayId = "NO_SYSTEM_OUT_IN_PRODUCTION",
      bugPatternName = "NO_SYSTEM_OUT_IN_PRODUCTION",
      aliases = Set("no-system-out"),
      checkerClass = classOf[NoSystemOutInProduction],
      description = "Detects System.out/System.err usage"
    ),
    ErrorProneRuleDef(
      displayId = "NO_IMPERATIVE_FOR_LOOPS",
      bugPatternName = "NO_IMPERATIVE_FOR_LOOPS",
      aliases = Set("no-imperative-for-loops"),
      checkerClass = classOf[NoImperativeForLoops],
      description = "Detects imperative for-loops"
    ),
    ErrorProneRuleDef(
      displayId = "no-parameter-mutation",
      bugPatternName = "NO_PARAMETER_MUTATION",
      aliases = Set("NO_PARAMETER_MUTATION", "parameter_mutation"),
      checkerClass = classOf[NoParameterMutation],
      description = "Flags parameter reassignment and mutator calls on parameter receivers"
    ),
    ErrorProneRuleDef(
      displayId = "no-boolean-flag-state",
      bugPatternName = "NO_BOOLEAN_FLAG_STATE",
      aliases = Set("NO_BOOLEAN_FLAG_STATE", "boolean_flag_state"),
      checkerClass = classOf[NoBooleanFlagState],
      description = "Flags mutable boolean locals used as control-flow state"
    ),
    ErrorProneRuleDef(
      displayId = "no-mutable-accumulator",
      bugPatternName = "NO_MUTABLE_ACCUMULATOR",
      aliases = Set("NO_MUTABLE_ACCUMULATOR", "mutable_accumulator"),
      checkerClass = classOf[NoMutableAccumulator],
      description = "Flags loop-built mutable accumulators consumed afterward"
    ),
    ErrorProneRuleDef(
      displayId = "no-production-recursion",
      bugPatternName = "NO_PRODUCTION_RECURSION",
      aliases = Set("NO_PRODUCTION_RECURSION", "production_recursion"),
      checkerClass = classOf[NoProductionRecursion],
      description = "Flags direct production recursion, tail recursion included"
    ),
    ErrorProneRuleDef(
      displayId = "no-misplaced-owned-exception",
      bugPatternName = "NO_MISPLACED_OWNED_EXCEPTION",
      aliases = Set("NO_MISPLACED_OWNED_EXCEPTION", "misplaced_owned_exception"),
      checkerClass = classOf[NoMisplacedOwnedException],
      description = "Flags owned exceptions declared outside an exception package"
    ),
    ErrorProneRuleDef(
      displayId = "no-owned-exception-without-errorcode",
      bugPatternName = "NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE",
      aliases = Set("NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE", "owned_exception_without_errorcode"),
      checkerClass = classOf[NoOwnedExceptionWithoutErrorCode],
      description = "Flags owned exceptions whose resolved hierarchy omits core-ng ErrorCode"
    ),
    ErrorProneRuleDef(
      displayId = "no-notnull-field-unassigned-before-validation",
      bugPatternName = "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
      aliases = Set(
        "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
        "notnull_field_unassigned_before_validation",
        "no-notnull-field-unassigned-before-publish",
        "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_PUBLISH"
      ),
      checkerClass = classOf[NoNotNullFieldUnassignedBeforeValidation],
      description = "Flags @NotNull fields reaching a core-ng validation boundary (publish/repository/mongo/webservice) unassigned"
    ),
    ErrorProneRuleDef(
      displayId = "no-mutation-only-local",
      bugPatternName = "NO_MUTATION_ONLY_LOCAL",
      aliases = Set("NO_MUTATION_ONLY_LOCAL", "mutation_only_local"),
      checkerClass = classOf[NoMutationOnlyLocal],
      description = "Flags freshly built locals whose only occurrences are discarded mutator calls"
    )
  )

  def invoke(args: Array[String]): ErrorProneResult =
    parseOptions(args) match
      case Left(message) =>
        val lines = usageLines(message)
        if message == ScanCliOptions.helpRequestedMessage then ErrorProneResult.Help(lines)
        else ErrorProneResult.Usage(lines)
      case Right(options) =>
        scan(options) match
          case Left(incomplete) => ErrorProneResult.Incomplete(incomplete)
          case Right(report)    => ErrorProneResult.Completed(report)

  private def scan(options: ScanCliOptions): Either[List[String], ScanReport] =
    val root = Paths.get("").toAbsolutePath.normalize
    val metadata = RepoMetadata.load(root)
    val absoluteFiles = options.filePaths.map(path => toAbsolutePath(root, path))
    val missingFiles = absoluteFiles.filterNot(Files.exists(_))
    if missingFiles.nonEmpty then
      Right(ScanReport(Nil, missingFiles.map(path => s"File not found: ${displayPath(root, path)}")))
    else
      resolveScanModule(metadata, absoluteFiles, options.moduleOverride) match
        case Left(error) =>
          Right(ScanReport(Nil, List(error)))
        case Right(module) =>
          val selectedRules = ruleCatalog.filter(rule =>
            RuleFilter.accepts(rule.displayId, rule.aliases + rule.bugPatternName, options.normalizedRuleFilter)
          )

          if selectedRules.isEmpty then
            Right(ScanReport(Nil, Nil))
          else
            runCompiler(root, metadata, module, absoluteFiles, selectedRules)

  private def runCompiler(
    root: Path,
    metadata: RepoMetadata,
    module: RepoModule,
    absoluteFiles: Seq[Path],
    selectedRules: Seq[ErrorProneRuleDef]
  ): Either[List[String], ScanReport] =
    ExternalClasspathResolver.resolve(metadata.transitiveExternalDependencies(module.path)) match
      case Left(diagnostic) =>
        Left(List(s"incomplete semantic execution for module ${module.path}: $diagnostic"))
      case Right(externalClasspathEntries) =>
        Right(runCompilerWithClasspath(root, metadata, module, absoluteFiles, selectedRules, externalClasspathEntries))

  private def runCompilerWithClasspath(
    root: Path,
    metadata: RepoMetadata,
    module: RepoModule,
    absoluteFiles: Seq[Path],
    selectedRules: Seq[ErrorProneRuleDef],
    externalClasspathEntries: Seq[Path]
  ): ScanReport =
    val scannerSupplier = ScannerSupplier.fromBugCheckerClasses(selectedRules.map(_.checkerClass)*)
    val compiler = new ErrorProneJavaCompiler(scannerSupplier)
    val diagnostics = new DiagnosticCollector[JavaFileObject]()
    val fileManager = compiler.getStandardFileManager(diagnostics, Locale.ENGLISH, StandardCharsets.UTF_8)
    val outputDirectory = Files.createTempDirectory("error-prone-local-classes")

    val sourcepathEntries = metadata.transitiveSourceRoots(module.path).filter(Files.exists(_))
    val localOutputEntries = moduleAndDependencyOutputs(metadata, module.path)
    val classpathEntries = (externalClasspathEntries ++ localOutputEntries).filter(Files.exists(_))

    val compilerOptions =
      baseCompilerOptions ++
        selectedRules.map(rule => s"-Xep:${rule.bugPatternName}:WARN") ++
        optionPair("-d", outputDirectory.toString) ++
        optionPair("-sourcepath", joinPath(sourcepathEntries)) ++
        optionPair("-classpath", joinPath(classpathEntries :+ Paths.get(System.getProperty("java.class.path"))))

    try
      val javaFiles = fileManager.getJavaFileObjectsFromFiles(absoluteFiles.map(_.toFile).asJava)
      val task = compiler.getTask(
        null,
        fileManager,
        diagnostics,
        compilerOptions.asJava,
        List.empty[String].asJava,
        javaFiles
      )
      task.call()
      val targetFileSet = absoluteFiles.map(_.normalize).toSet
      val rendered = diagnostics.getDiagnostics.asScala.toSeq
        .filter(shouldRender(_, targetFileSet))
        .map(renderDiagnostic(root, _, selectedRules))
      val findings = rendered.collect { case Right(finding) => finding }.sortBy(finding => (finding.file, finding.line, finding.rule))
      val errors = rendered.collect { case Left(error) => error }
      ScanReport(findings, errors)
    finally
      fileManager.close()
      deleteRecursively(outputDirectory)

  private val baseCompilerOptions = Seq(
    "-XDcompilePolicy=simple",
    "--should-stop=ifError=FLOW",
    "-proc:none",
    "-XepDisableAllChecks"
  )

  private def optionPair(flag: String, value: String): Seq[String] =
    Option.when(value.nonEmpty)(Seq(flag, value)).getOrElse(Nil)

  private def joinPath(paths: Seq[Path]): String =
    paths.distinct.map(_.toString).mkString(File.pathSeparator)

  private def moduleAndDependencyOutputs(metadata: RepoMetadata, modulePath: String): Seq[Path] =
    (metadata.module(modulePath).toSeq ++ metadata.transitiveProjectDependencies(modulePath)).flatMap { repoModule =>
      Seq(
        repoModule.directory.resolve("build/classes/java/main"),
        repoModule.directory.resolve("build/resources/main")
      )
    }.distinct

  private def resolveScanModule(
    metadata: RepoMetadata,
    absoluteFiles: Seq[Path],
    moduleOverride: Option[String]
  ): Either[String, RepoModule] =
    moduleOverride match
      case Some(modulePath) =>
        metadata.module(modulePath).toRight(s"Unknown Gradle module override: $modulePath")
      case None =>
        val inferredModules = absoluteFiles.flatMap(metadata.inferModule).distinct
        if inferredModules.isEmpty then
          Left("Unable to infer a single owning module. Pass --module <gradle-module> for targeted scans.")
        else if inferredModules.size == 1 then
          Right(inferredModules.head)
        else
          Left(
            s"Mixed-module input batch is not supported in v1. Group files by module or pass --module explicitly: ${inferredModules.map(_.path).mkString(", ")}"
          )

  private def parseOptions(args: Array[String]): Either[String, ScanCliOptions] =
    Try(ScanCliOptions.parse(args)).toEither.left.map(_.getMessage)

  private def usageLines(message: String): List[String] =
    List(
      message,
      "",
      "ErrorProneScan -- module-aware local Error Prone runner",
      "",
      "Usage:",
      "  ./tools/error-prone-scan.sc [--module <gradle-module>] [--rules <rule1,rule2>] <File.java> [<File2.java> ...]",
      "",
      "Available rules:",
    ) ++ ruleCatalog.map(rule => s"  - ${rule.displayId.padTo(32, ' ')}${rule.description}").toList

  private def shouldRender(diagnostic: Diagnostic[? <: JavaFileObject], targetFiles: Set[Path]): Boolean =
    val isTargetFile = Option(diagnostic.getSource).exists(source => targetFiles.contains(Paths.get(source.toUri).normalize))
    isTargetFile && (
      diagnostic.getKind == Diagnostic.Kind.ERROR ||
      diagnostic.getKind == Diagnostic.Kind.WARNING ||
      diagnostic.getKind == Diagnostic.Kind.MANDATORY_WARNING
    )

  private def renderDiagnostic(
    root: Path,
    diagnostic: Diagnostic[? <: JavaFileObject],
    selectedRules: Seq[ErrorProneRuleDef]
  ): Either[String, LintFinding] =
    val sourcePath = Option(diagnostic.getSource).map(source => displayPath(root, Paths.get(source.toUri))).getOrElse("<unknown>")
    val lineNumber = diagnostic.getLineNumber
    val line = if lineNumber > 0 then lineNumber.toInt else 0
    val lineSuffix = if lineNumber > 0 then s":$lineNumber" else ""
    val message = diagnostic.getMessage(Locale.ENGLISH)
    selectedRules.find(rule => message.contains(rule.bugPatternName)) match
      case Some(rule) =>
        Right(LintFinding(file = sourcePath, line = line, rule = rule.displayId, message = message, severity = "warning"))
      case None =>
        Left(s"$sourcePath$lineSuffix: $message")

  private def toAbsolutePath(root: Path, rawFilePath: String): Path =
    val path = Paths.get(rawFilePath)
    if path.isAbsolute then path.normalize else root.resolve(path).normalize

  private def displayPath(root: Path, absolutePath: Path): String =
    Try(root.relativize(absolutePath).toString).toOption.filter(_.nonEmpty).getOrElse(absolutePath.toString)

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try
        stream.iterator().asScala
          .toSeq
          .sortBy(_.toString.length)
          .reverse
          .foreach(Files.deleteIfExists)
      finally stream.close()
