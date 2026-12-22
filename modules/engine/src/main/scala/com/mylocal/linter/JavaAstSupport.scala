package com.mylocal.linter

import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  EnumConstantDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  Parameter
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

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

def lineOf(node: Node): Int =
  node.getRange.map(_.begin.line).orElse(-1)

def currentPackageName(compilationUnit: CompilationUnit): String =
  compilationUnit.getPackageDeclaration.toScala.map(_.getNameAsString).getOrElse("")

def outermostEnclosingClass(node: Node): Option[ClassOrInterfaceDeclaration] =
  Iterator
    .iterate(node.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala)(
      _.flatMap(_.findAncestor(classOf[ClassOrInterfaceDeclaration]).toScala)
    )
    .takeWhile(_.nonEmpty)
    .flatten
    .toSeq
    .lastOption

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

def directReceiverName(expression: Expression): Option[String] =
  expression match
    case nameExpr: NameExpr =>
      Some(nameExpr.getNameAsString)
    case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
      Some(fieldAccessExpr.getNameAsString)
    case _ =>
      None

def directReceiverName(call: MethodCallExpr): Option[String] =
  call.getScope.toScala.flatMap(directReceiverName)

def methodBody(method: MethodDeclaration): Option[BlockStmt] =
  method.getBody.toScala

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
  rawTypeName(typeText).split("\\.").lastOption.getOrElse(typeText)

def sameExpression(left: Expression, right: Expression): Boolean =
  unwrapExpression(left).toString == unwrapExpression(right).toString

def nullComparedExpression(
    expression: Expression,
    operator: BinaryExpr.Operator
): Option[Expression] =
  unwrapExpression(expression) match
    case binaryExpr: BinaryExpr if binaryExpr.getOperator == operator =>
      if isNullLiteral(binaryExpr.getLeft) then Some(binaryExpr.getRight)
      else if isNullLiteral(binaryExpr.getRight) then Some(binaryExpr.getLeft)
      else None
    case _ =>
      None

def nullGuardedConditionalBranches(conditionalExpr: ConditionalExpr): Option[(Expression, Expression, Expression)] =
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
      methodCallExpr.getScope.toScala.exists(_.toString == "List")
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
      containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)
    case _ =>
      false

def lambdaBodyExpression(lambdaExpr: LambdaExpr): Option[Expression] =
  lambdaExpr.getBody match
    case expressionStmt: ExpressionStmt =>
      Some(expressionStmt.getExpression)
    case blockStmt: BlockStmt =>
      blockStmt.getStatements.asScala.toSeq.collectFirst { case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala
      }.flatten
    case _ =>
      None

def lambdaOwningMethodName(lambdaExpr: LambdaExpr): Option[String] =
  Iterator
    .iterate(lambdaExpr.getParentNode.toScala)(_.flatMap(_.getParentNode.toScala))
    .takeWhile(_.nonEmpty)
    .flatten
    .collectFirst {
      case methodCallExpr: MethodCallExpr if methodCallExpr.getArguments.asScala.exists(_ == lambdaExpr) =>
        methodCallExpr.getNameAsString
    }

def methodCallScopeChain(methodCallExpr: MethodCallExpr): Seq[MethodCallExpr] =
  Iterator
    .iterate(Option(methodCallExpr))(
      _.flatMap(_.getScope.toScala.collect { case scopeMethodCall: MethodCallExpr => scopeMethodCall })
    )
    .takeWhile(_.nonEmpty)
    .flatten
    .toSeq

def blankCheckExpression(methodCallExpr: MethodCallExpr): Option[Expression] =
  Option.when(isBlankCheckCall(methodCallExpr)) {
    if methodCallExpr.getArguments.size() == 1 then methodCallExpr.getArgument(0)
    else methodCallExpr.getScope.toScala.getOrElse(methodCallExpr)
  }

def emptyCheckExpression(methodCallExpr: MethodCallExpr): Option[Expression] =
  Option.when(
    methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent
  )(methodCallExpr.getScope.get)

def isBlankCheckCall(methodCallExpr: MethodCallExpr): Boolean =
  (methodCallExpr.getNameAsString == "isBlank" &&
    methodCallExpr.getScope.toScala.exists(_.toString == "Strings")) ||
    (methodCallExpr.getNameAsString == "isBlank" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.isPresent)

def mapLambdaFieldExpression(expression: Expression): Option[Expression] =
  unwrapExpression(expression) match
    case lambdaExpr: LambdaExpr =>
      lambdaBodyExpression(lambdaExpr)
    case _ =>
      None

def camelWords(value: String): Seq[String] =
  value.split("(?=[A-Z])").toSeq.filter(_.nonEmpty)

def annotationStringValue(annotation: AnnotationExpr, names: Set[String] = Set("name", "value")): Option[String] =
  annotation match
    case normalAnnotationExpr: NormalAnnotationExpr =>
      normalAnnotationExpr.getPairs.asScala.toSeq.collectFirst(Function.unlift { pair =>
        Option
          .when(names.contains(pair.getNameAsString)) {
            pair.getValue match
              case literal: LiteralStringValueExpr => Some(literal.getValue)
              case _                               => None
          }
          .flatten
      })
    case annotationExpr if annotationExpr.isSingleMemberAnnotationExpr =>
      annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
        case literal: LiteralStringValueExpr => Some(literal.getValue)
        case _                               => None
    case _ =>
      None

def annotationStringValue(node: Node, annotationName: String): Option[String] =
  val annotations = node match
    case fieldDeclaration: FieldDeclaration               => fieldDeclaration.getAnnotations.asScala.toSeq
    case parameter: Parameter                             => parameter.getAnnotations.asScala.toSeq
    case enumConstantDeclaration: EnumConstantDeclaration => enumConstantDeclaration.getAnnotations.asScala.toSeq
    case _                                                => Nil

  annotations.find(_.getNameAsString == annotationName).flatMap(annotationStringValue(_))

def pathAnnotationValue(annotation: AnnotationExpr): Option[String] =
  annotation match
    case normalAnnotationExpr: NormalAnnotationExpr if normalAnnotationExpr.getNameAsString == "Path" =>
      normalAnnotationExpr.getPairs.asScala.toSeq.collectFirst(Function.unlift { pair =>
        Option
          .when(pair.getNameAsString == "value") {
            pair.getValue match
              case literal: LiteralStringValueExpr => Some(literal.getValue)
              case _                               => None
          }
          .flatten
      })
    case annotationExpr if annotationExpr.getNameAsString == "Path" && annotationExpr.isSingleMemberAnnotationExpr =>
      annotationExpr.asSingleMemberAnnotationExpr().getMemberValue match
        case literal: LiteralStringValueExpr => Some(literal.getValue)
        case _                               => None
    case _ =>
      None

def isAllCapsConstant(name: String): Boolean =
  name.nonEmpty &&
    name.exists(_.isUpper) &&
    name.forall(ch => ch.isUpper || ch.isDigit || ch == '_')

def isPlacementGatePath(displayPath: String): Boolean =
  displayPath.contains("/src/main/java/") || displayPath.startsWith("tools/fixtures/java-lint")

val validationLambdaMethodNames = Set("filter", "peek", "forEach", "allMatch", "anyMatch", "noneMatch")
