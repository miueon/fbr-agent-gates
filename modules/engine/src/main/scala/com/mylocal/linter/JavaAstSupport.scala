package com.mylocal.linter

import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  EnumConstantDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  Parameter,
  TypeDeclaration
}
import com.github.javaparser.ast.expr.{
  AnnotationExpr,
  BinaryExpr,
  ConditionalExpr,
  EnclosedExpr,
  Expression,
  FieldAccessExpr,
  LambdaExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  NameExpr,
  NormalAnnotationExpr,
  NullLiteralExpr
}
import com.github.javaparser.ast.stmt.{BlockStmt, ExpressionStmt, IfStmt, ReturnStmt, Statement, ThrowStmt}
import com.github.javaparser.ast.{CompilationUnit, Node}
import kyo.{Absent, Maybe, Present}

import scala.jdk.CollectionConverters.*

final case class AnnotationNameResolution(
    singleImports: Seq[(String, String)],
    wildcardPrefixes: Seq[String],
    declaredTypeNames: Set[String]
):
  def resolve(writtenName: String): Maybe[String] =
    if writtenName.contains('.') then
      val segments = writtenName.split('.').toSeq
      segments.headOption
        .flatMap(first =>
          singleImports.collectFirst {
            case (simple, imported) if simple == first =>
              s"$imported.${segments.drop(1).mkString(".")}"
          }
        )
        .map(resolved => Present(resolved))
        .getOrElse(Present(writtenName))
    else if declaredTypeNames.contains(writtenName) then Absent
    else
      val candidates = singleImports.collect { case (simple, imported) if simple == writtenName => imported } ++
        wildcardPrefixes.map(prefix => s"$prefix.$writtenName")
      candidates.distinct match
        case Seq(single) => Present(single)
        case _           => Absent

  def resolveAll(annotations: Seq[AnnotationExpr]): Set[String] =
    annotations.flatMap(annotation => resolve(annotation.getNameAsString).toChunk).toSet
end AnnotationNameResolution

def annotationNameResolution(compilationUnit: CompilationUnit): AnnotationNameResolution =
  val imports = compilationUnit.getImports.asScala.toSeq
  val singleImports =
    imports.filterNot(_.isAsterisk).map(imp => (imp.getNameAsString.split('.').last, imp.getNameAsString))
  val wildcardPrefixes = imports.filter(_.isAsterisk).map(_.getNameAsString.stripSuffix(".*"))
  val declaredTypeNames =
    compilationUnit.findAll(classOf[TypeDeclaration[?]]).asScala.map(_.getNameAsString).toSet
  AnnotationNameResolution(singleImports, wildcardPrefixes, declaredTypeNames)

def hasResolvedAnnotation(
    annotations: Seq[AnnotationExpr],
    resolution: AnnotationNameResolution,
    qualifiedName: String
): Boolean =
  annotations.exists(annotation => resolution.resolve(annotation.getNameAsString).exists(_ == qualifiedName))

def lineOf(node: Node): Int =
  maybeFromOptional(node.getRange).map(_.begin.line).getOrElse(-1)

def currentPackageName(compilationUnit: CompilationUnit): String =
  maybeFromOptional(compilationUnit.getPackageDeclaration).map(_.getNameAsString).getOrElse("")

def outermostEnclosingClass(node: Node): Maybe[ClassOrInterfaceDeclaration] =
  Maybe.fromOption(
    Iterator
      .iterate(maybeFromOptional(node.findAncestor(classOf[ClassOrInterfaceDeclaration])))(
        _.flatMap(ancestor => maybeFromOptional(ancestor.findAncestor(classOf[ClassOrInterfaceDeclaration])))
      )
      .takeWhile(_.nonEmpty)
      .flatten
      .toSeq
      .lastOption
  )

def unwrapExpression(expression: Expression): Expression =
  expression match
    case enclosedExpr: EnclosedExpr => unwrapExpression(enclosedExpr.getInner)
    case _                          => expression

def isProductionJavaOrFixturePath(displayPath: String): Boolean =
  val normalizedDisplayPath = displayPath.replace('\\', '/')
  normalizedDisplayPath.contains("/src/main/java/") || normalizedDisplayPath.contains("tools/fixtures/java-lint/")

def isProductionJavaNonTestOrFixturePath(displayPath: String): Boolean =
  isProductionJavaOrFixturePath(displayPath) && !displayPath.contains("/src/test/java/")

def isApiContractPath(displayPath: String): Boolean =
  val normalizedDisplayPath = displayPath.replace('\\', '/')
  normalizedDisplayPath.matches(
    """.*/(backend|frontend|integration|library)/[^/]*(?:-interface|-api)/src/main/java/.*"""
  ) ||
  normalizedDisplayPath.contains("tools/fixtures/java-lint/")

def directReceiverName(expression: Expression): Maybe[String] =
  expression match
    case nameExpr: NameExpr =>
      Present(nameExpr.getNameAsString)
    case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
      Present(fieldAccessExpr.getNameAsString)
    case _ =>
      Absent

def directReceiverName(call: MethodCallExpr): Maybe[String] =
  maybeFromOptional(call.getScope).flatMap(directReceiverName)

def methodBody(method: MethodDeclaration): Maybe[BlockStmt] =
  maybeFromOptional(method.getBody)

def hasAnnotation(node: Node, annotationName: String): Boolean =
  node match
    case fieldDeclaration: FieldDeclaration =>
      fieldDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
    case methodDeclaration: MethodDeclaration =>
      methodDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
    case parameter: Parameter =>
      parameter.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
    case enumConstantDeclaration: EnumConstantDeclaration =>
      enumConstantDeclaration.getAnnotations.asScala.exists(_.getNameAsString == annotationName)
    case _ =>
      false

def rawTypeName(typeDescription: String): String =
  typeDescription.takeWhile(_ != '<')

def rawTypeText(typeText: String): String =
  kyo.Chunk.from(rawTypeName(typeText).split("\\.")).lastMaybe.getOrElse(typeText)

def sameExpression(left: Expression, right: Expression): Boolean =
  unwrapExpression(left).toString == unwrapExpression(right).toString

def nullComparedExpression(
    expression: Expression,
    operator: BinaryExpr.Operator
): Maybe[Expression] =
  unwrapExpression(expression) match
    case binaryExpr: BinaryExpr if binaryExpr.getOperator == operator =>
      if isNullLiteral(binaryExpr.getLeft) then Present(binaryExpr.getRight)
      else if isNullLiteral(binaryExpr.getRight) then Present(binaryExpr.getLeft)
      else Absent
    case _ =>
      Absent

def nullGuardedConditionalBranches(conditionalExpr: ConditionalExpr): Maybe[(Expression, Expression, Expression)] =
  nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
    .map(checkedExpression => (checkedExpression, conditionalExpr.getThenExpr, conditionalExpr.getElseExpr))
    .orElse(
      nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        .map(checkedExpression => (checkedExpression, conditionalExpr.getElseExpr, conditionalExpr.getThenExpr))
    )

def isListOfCall(expression: Expression): Boolean =
  unwrapExpression(expression) match
    case methodCallExpr: MethodCallExpr =>
      methodCallExpr.getNameAsString == "of" &&
      methodCallExpr.getArguments.isEmpty &&
      maybeFromOptional(methodCallExpr.getScope).exists(_.toString == "List")
    case _ =>
      false

def isNullLiteral(expression: Expression): Boolean =
  unwrapExpression(expression).isInstanceOf[NullLiteralExpr]

def containsThrowStatement(statement: Statement): Boolean =
  statement match
    case _: ThrowStmt => true
    case blockStmt: BlockStmt =>
      blockStmt.getStatements.asScala.exists(containsThrowStatement)
    case ifStmt: IfStmt =>
      containsThrowStatement(ifStmt.getThenStmt) || maybeFromOptional(ifStmt.getElseStmt).exists(containsThrowStatement)
    case _ =>
      false

def lambdaBodyExpression(lambdaExpr: LambdaExpr): Maybe[Expression] =
  lambdaExpr.getBody match
    case expressionStmt: ExpressionStmt =>
      Present(expressionStmt.getExpression)
    case blockStmt: BlockStmt =>
      Maybe
        .fromOption(blockStmt.getStatements.asScala.toSeq.collectFirst { case returnStmt: ReturnStmt =>
          maybeFromOptional(returnStmt.getExpression)
        })
        .flatten
    case _ =>
      Absent

def lambdaOwningMethodName(lambdaExpr: LambdaExpr): Maybe[String] =
  Maybe.fromOption(
    Iterator
      .iterate(maybeFromOptional(lambdaExpr.getParentNode))(
        _.flatMap(parent => maybeFromOptional(parent.getParentNode))
      )
      .takeWhile(_.nonEmpty)
      .flatten
      .collectFirst {
        case methodCallExpr: MethodCallExpr if methodCallExpr.getArguments.asScala.exists(_ == lambdaExpr) =>
          methodCallExpr.getNameAsString
      }
  )

def methodCallScopeChain(methodCallExpr: MethodCallExpr): Seq[MethodCallExpr] =
  Iterator
    .iterate[Maybe[MethodCallExpr]](Present(methodCallExpr))(
      _.flatMap(call =>
        maybeFromOptional(call.getScope).collect { case scopeMethodCall: MethodCallExpr => scopeMethodCall }
      )
    )
    .takeWhile(_.nonEmpty)
    .flatten
    .toSeq

def blankCheckExpression(methodCallExpr: MethodCallExpr): Maybe[Expression] =
  Maybe.when(isBlankCheckCall(methodCallExpr)) {
    if methodCallExpr.getArguments.size() == 1 then methodCallExpr.getArgument(0)
    else maybeFromOptional(methodCallExpr.getScope).getOrElse(methodCallExpr)
  }

def emptyCheckExpression(methodCallExpr: MethodCallExpr): Maybe[Expression] =
  Maybe.when(
    methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent
  )(methodCallExpr.getScope.get)

def isBlankCheckCall(methodCallExpr: MethodCallExpr): Boolean =
  (methodCallExpr.getNameAsString == "isBlank" &&
    maybeFromOptional(methodCallExpr.getScope).exists(_.toString == "Strings")) ||
    (methodCallExpr.getNameAsString == "isBlank" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent)

def mapLambdaFieldExpression(expression: Expression): Maybe[Expression] =
  unwrapExpression(expression) match
    case lambdaExpr: LambdaExpr =>
      lambdaBodyExpression(lambdaExpr)
    case _ =>
      Absent

def camelWords(value: String): Seq[String] =
  value.split("(?=[A-Z])").toSeq.filter(_.nonEmpty)

def annotationStringValue(annotation: AnnotationExpr, names: Set[String] = Set("name", "value")): Maybe[String] =
  annotation match
    case normalAnnotationExpr: NormalAnnotationExpr =>
      firstLiteralPairValue(normalAnnotationExpr.getPairs.asScala.toSeq, pair => names.contains(pair.getNameAsString))
    case annotationExpr if annotationExpr.isSingleMemberAnnotationExpr =>
      annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
        case literal: LiteralStringValueExpr => Present(literal.getValue)
        case _                               => Absent
    case _ =>
      Absent

def annotationStringValue(node: Node, annotationName: String): Maybe[String] =
  val annotations = node match
    case fieldDeclaration: FieldDeclaration               => fieldDeclaration.getAnnotations.asScala.toSeq
    case parameter: Parameter                             => parameter.getAnnotations.asScala.toSeq
    case enumConstantDeclaration: EnumConstantDeclaration => enumConstantDeclaration.getAnnotations.asScala.toSeq
    case _                                                => Nil

  Maybe.fromOption(annotations.find(_.getNameAsString == annotationName)).flatMap(annotationStringValue(_))

def pathAnnotationValue(annotation: AnnotationExpr): Maybe[String] =
  annotation match
    case normalAnnotationExpr: NormalAnnotationExpr if normalAnnotationExpr.getNameAsString == "Path" =>
      firstLiteralPairValue(normalAnnotationExpr.getPairs.asScala.toSeq, _.getNameAsString == "value")
    case annotationExpr if annotationExpr.getNameAsString == "Path" && annotationExpr.isSingleMemberAnnotationExpr =>
      annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
        case literal: LiteralStringValueExpr => Present(literal.getValue)
        case _                               => Absent
    case _ =>
      Absent

private def firstLiteralPairValue(
    pairs: Seq[com.github.javaparser.ast.expr.MemberValuePair],
    nameMatches: com.github.javaparser.ast.expr.MemberValuePair => Boolean
): Maybe[String] =
  var result: Maybe[String] = Absent
  val iterator              = pairs.iterator
  while iterator.hasNext && result.isEmpty do
    val pair = iterator.next()
    if nameMatches(pair) then
      pair.getValue match
        case literal: LiteralStringValueExpr => result = Present(literal.getValue)
        case _                               => ()
  result

def isAllCapsConstant(name: String): Boolean =
  name.nonEmpty &&
    name.exists(_.isUpper) &&
    name.forall(ch => ch.isUpper || ch.isDigit || ch == '_')

def isPlacementGatePath(displayPath: String): Boolean =
  displayPath.contains("/src/main/java/") || displayPath.startsWith("tools/fixtures/java-lint")

def isTestJavaPath(displayPath: String): Boolean =
  displayPath.contains("/src/test/java/")

val validationLambdaMethodNames = Set("filter", "peek", "forEach", "allMatch", "anyMatch", "noneMatch")
