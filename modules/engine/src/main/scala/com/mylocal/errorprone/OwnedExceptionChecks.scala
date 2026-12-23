package com.mylocal.errorprone
import com.google.errorprone.BugPattern.SeverityLevel
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.matchers.Description
import com.google.errorprone.util.ASTHelpers
import com.google.errorprone.{BugPattern, VisitorState}
import com.sun.source.tree.ClassTree
import kyo.{Maybe, Present}

import javax.lang.model.`type`.DeclaredType
import javax.lang.model.element.{Element, ElementKind, PackageElement, TypeElement}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

object OwnedException:
  private val throwableName        = "java.lang.Throwable"
  private val errorCodeName        = "core.framework.log.ErrorCode"
  private val responseStatusName   = "core.framework.api.web.service.ResponseStatus"
  private val foreignModulePattern = """(^|/)(library|client)/""".r

  def sourcePath(state: VisitorState): String =
    Maybe(state.getPath)
      .map(path => path.getCompilationUnit.getSourceFile.toUri.getPath.replace('\\', '/'))
      .getOrElse("")

  def isForeignModule(state: VisitorState): Boolean =
    foreignModulePattern.findFirstIn(sourcePath(state)).isDefined

  private def qualifiedName(element: Element): String =
    element match
      case typeElement: TypeElement => typeElement.getQualifiedName.toString
      case other                    => other.toString

  private def supertypeElements(element: Element): List[Element] =
    val visited = mutable.Set.empty[String]
    val pending = mutable.Queue.empty[Element]
    val found   = mutable.ArrayBuffer.empty[Element]
    pending.enqueue(element)
    while pending.nonEmpty do
      val current = pending.dequeue()
      if visited.add(qualifiedName(current)) then
        found += current
        current match
          case typeElement: TypeElement =>
            Maybe(typeElement.getSuperclass)
              .collect { case declared: DeclaredType => declared.asElement }
              .foreach(pending.enqueue)
            typeElement.getInterfaces.asScala.foreach {
              case declared: DeclaredType => pending.enqueue(declared.asElement)
              case _                      => ()
            }
          case _ => ()
    found.toList
  end supertypeElements

  private def closureDeclares(element: Element, annotationName: String): Boolean =
    supertypeElements(element).exists { current =>
      current.getAnnotationMirrors.asScala.exists { mirror =>
        Maybe(mirror.getAnnotationType)
          .map(_.asElement)
          .exists(annotationElement => qualifiedName(annotationElement) == annotationName)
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
    var current: Maybe[Element] = Maybe(element)
    var resolved                = Maybe.empty[String]
    while current.isDefined && resolved.isEmpty do
      val item = current.get
      if item.getKind == ElementKind.PACKAGE then
        resolved = item match
          case packageElement: PackageElement => Present(packageElement.getQualifiedName.toString)
          case other                          => Present(other.toString)
      else current = Maybe(item.getEnclosingElement)
    resolved.getOrElse("")

  def inExceptionPackage(element: Element): Boolean =
    packageName(element).split('.').contains("exception")

  def isOwnedException(element: Element, state: VisitorState): Boolean =
    element != null &&
      !isForeignModule(state) &&
      isThrowableSubtype(element) &&
      (hasResponseStatusMarker(element) || inExceptionPackage(element))
end OwnedException

@BugPattern(
  name = "NO_MISPLACED_OWNED_EXCEPTION",
  summary = "Owned production exceptions must live under an exception package",
  explanation = "Flags a class that resolves to a Throwable subtype and is owned by an FBR module (not a library or " +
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
end NoMisplacedOwnedException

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
    if OwnedException.isOwnedException(exceptionClass, state) && !OwnedException.implementsErrorCode(exceptionClass)
    then
      buildDescription(tree)
        .setMessage(
          s"owned exception '${exceptionClass.getSimpleName}' does not implement core.framework.log.ErrorCode; " +
            "declare errorCode() (or extend an exception that does) so the failure carries a stable code"
        )
        .build()
    else Description.NO_MATCH
end NoOwnedExceptionWithoutErrorCode
