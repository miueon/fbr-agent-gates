package com.mylocal.linter

import com.github.javaparser.ast.Node
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, FieldDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.{
  BinaryExpr,
  ConditionalExpr,
  EnclosedExpr,
  Expression,
  FieldAccessExpr,
  LambdaExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr,
  NullLiteralExpr,
  SwitchExpr,
  UnaryExpr
}
import com.github.javaparser.ast.stmt.{
  BlockStmt,
  ExpressionStmt,
  IfStmt,
  ReturnStmt,
  Statement,
  SwitchEntry,
  SwitchStmt
}
import com.github.javaparser.resolution.declarations.{ResolvedEnumConstantDeclaration, ResolvedValueDeclaration}
import com.mylocal.tooling.LintFinding

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Try

final case class EnumConverterMatch(
    lineNode: Node,
    sourceExpression: Expression,
    targetEnumOwner: String,
    defaultExpression: Option[Expression] = None
)

final case class RedundantEnumConverterNullGuardMatch(
    lineNode: Node,
    sourceExpression: Expression
)

final case class NotNullEnumConverterNullableMatch(
    lineNode: Node,
    sourceExpression: Expression,
    targetEnumOwner: String,
    originLabels: Seq[String]
)

final case class NullLiftMatch(
    lineNode: Node,
    sourceExpression: Expression
)

final case class CollectionNullEmptyMatch(
    lineNode: Node,
    collectionExpression: Expression,
    preferMethod: String
)

final case class SafeListMatch(
    lineNode: Node,
    listExpression: Expression
)

object NullabilityRules:
  val scanPublicOrDomainNullReturn: RuleScan = (context, fileIndex, _) =>
    val isDomainPath = context.displayPath.contains("/domain/") || context.displayPath.contains("""\domain\""")
    val isMainPath   = context.displayPath.contains("/src/main/") || context.displayPath.contains("""\src\main\""")

    fileIndex.returnStatements.collect {
      case returnStmt
          if returnStmt.getExpression.toScala.exists(_.isInstanceOf[NullLiteralExpr]) &&
            returnStmt.findAncestor(classOf[MethodDeclaration]).toScala.exists { method =>
              val inWebServiceImpl = method
                .findAncestor(classOf[ClassOrInterfaceDeclaration])
                .toScala
                .exists(_.getNameAsString.endsWith("WebServiceImpl"))
              !inWebServiceImpl && ((isMainPath && method.isPublic) || isDomainPath)
            } =>
        val methodName =
          returnStmt.findAncestor(classOf[MethodDeclaration]).toScala.map(_.getNameAsString).getOrElse("<unknown>")
        LintFinding(
          file = context.displayPath,
          line = lineOf(returnStmt),
          rule = "NO_PUBLIC_OR_DOMAIN_NULL_RETURN",
          message =
            s"method '$methodName' returns null; prefer Optional, Either, or a real value contract (only classes named `*WebServiceImpl` are exempt)"
        )
    }

  val scanDbPrimaryKeyNoNotNull: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.collect {
      case fieldDeclaration
          if hasAnnotation(fieldDeclaration, "PrimaryKey") &&
            hasAnnotation(fieldDeclaration, "NotNull") =>
        val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(fieldDeclaration),
          rule = "db-primary-key-no-not-null",
          message =
            s"database primary key field '$fieldNames' must not declare @NotNull; core-ng treats primary keys separately"
        )
    }

  val dbPrimaryKeyNoNotNullApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/")

  val scanCacheLoaderNoNull: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodCalls.collect {
      case methodCallExpr
          if isCacheGetCall(methodCallExpr, fileIndex) &&
            methodCallExpr.getArgument(1).isInstanceOf[LambdaExpr] &&
            lambdaReturnsNull(methodCallExpr.getArgument(1).asInstanceOf[LambdaExpr]) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodCallExpr),
          rule = "cache-loader-no-null",
          message =
            "Cache.get loader returns null; core-ng cache loaders must return a real value or let failure propagate"
        )
    }

  val cacheLoaderNoNullApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/")

  val scanPreferEnumConverterNullableSameName: RuleScan = (context, fileIndex, _) =>
    val findings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toSeq.flatMap { body =>
        val conditionalMatches =
          body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(enumConverterConditionalMatch)
        val ifMatches       = body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap(enumConverterIfGuardMatch)
        val optionalMatches = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(enumConverterOptionalMatch)
        (conditionalMatches ++ ifMatches ++ optionalMatches).map(enumConverterFinding(context, _))
      }
    }

    findings
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val preferEnumConverterNullableSameNameApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoRedundantEnumConverterNullCheck: RuleScan = (context, fileIndex, _) =>
    val findings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toSeq.flatMap { body =>
        val ifMatches = body
          .findAll(classOf[IfStmt])
          .asScala
          .toSeq
          .flatMap(redundantEnumConverterNullGuardMatch)
        val conditionalMatches = body
          .findAll(classOf[ConditionalExpr])
          .asScala
          .toSeq
          .flatMap(redundantEnumConverterNullGuardMatch)
        (ifMatches ++ conditionalMatches).map(redundantEnumConverterNullGuardFinding(context, _))
      }
    }

    findings
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val noRedundantEnumConverterNullCheckApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoEnumConverterNullableForNotNull: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toSeq
      .flatMap { memo =>
        fileIndex.methodCalls
          .flatMap(notNullEnumConverterNullableMatch(_, memo))
          .map(notNullEnumConverterNullableFinding(context, _))
      }
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val noEnumConverterNullableForNotNullApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanPreferSameNameEnumConversion: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toSeq.flatMap { body =>
          val switchExprMatches = body.findAll(classOf[SwitchExpr]).asScala.toSeq.flatMap { switchExpr =>
            sameNameEnumSwitchMatch(switchExpr, switchExpr.getSelector, switchExpr.getEntries.asScala.toSeq)
          }
          val switchStmtMatches = body.findAll(classOf[SwitchStmt]).asScala.toSeq.flatMap { switchStmt =>
            sameNameEnumSwitchMatch(switchStmt, switchStmt.getSelector, switchStmt.getEntries.asScala.toSeq)
          }
          switchExprMatches ++ switchStmtMatches
        }
      }
      .map(matchResult => sameNameEnumConversionFinding(context, matchResult, semanticMemoOpt))
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val preferSameNameEnumConversionApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoRedundantNullabilityOnProvenNotNull: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toSeq
      .flatMap { memo =>
        fileIndex.methodDeclarations.flatMap { method =>
          methodBody(method).toSeq.flatMap { body =>
            val binaryFindings = body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap { binaryExpr =>
              for
                checkedExpression <- nullSensitiveBinaryExpression(binaryExpr)
                if !ownedByAnnotationOwnedValidation(binaryExpr)
                proven <- provenNonNullOf(memo, checkedExpression)
              yield redundantNullabilityFinding(context, binaryExpr, checkedExpression, proven)
            }
            val callFindings = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { methodCallExpr =>
              for
                checkedExpression <- nullSensitiveCallArgument(methodCallExpr)
                proven            <- provenNonNullOf(memo, checkedExpression)
              yield redundantNullabilityFinding(context, methodCallExpr, checkedExpression, proven)
            }
            binaryFindings ++ callFindings
          }
        }
      }
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val noRedundantNullabilityOnProvenNotNullApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanPreferNullUtilsNullLift: RuleScan = (context, fileIndex, _) =>
    val findings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toSeq.flatMap { body =>
        val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(nullLiftConditionalMatch)
        val optionalMatches    = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(nullUtilsOptionalMatch)
        (conditionalMatches ++ optionalMatches).map(nullLiftFinding(context, _))
      }
    }

    findings
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val preferNullUtilsNullLiftApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanPreferCollectionUtilNullEmptyCheck: RuleScan = (context, fileIndex, _) =>
    val findings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toSeq.flatMap { body =>
        body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap { binaryExpr =>
          collectionNullEmptyBranches(binaryExpr)
            .flatMap { case (collectionExpression, preferMethod) =>
              resolvedExpressionTypeDescription(collectionExpression)
                .filter(looksLikeCollectionTypeDescription)
                .map(_ => CollectionNullEmptyMatch(binaryExpr, collectionExpression, preferMethod))
            }
            .map(collectionNullEmptyFinding(context, _))
        }
      }
    }

    findings
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val preferCollectionUtilNullEmptyCheckApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanPreferCollectionUtilSafeList: RuleScan = (context, fileIndex, _) =>
    val findings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toSeq.flatMap { body =>
        val conditionalMatches = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap(safeListConditionalMatch)
        val optionalMatches    = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap(safeListOptionalMatch)
        (conditionalMatches ++ optionalMatches).flatMap { matchResult =>
          resolvedExpressionTypeDescription(matchResult.listExpression)
            .filter(looksLikeListTypeDescription)
            .map(_ => safeListFinding(context, matchResult))
        }
      }
    }

    findings
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val preferCollectionUtilSafeListApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  private def nullableConditionalBranches(conditionalExpr: ConditionalExpr): Option[(Expression, Expression)] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Option.when(isNullLiteral(conditionalExpr.getThenExpr) && !isNullLiteral(conditionalExpr.getElseExpr)) {
          checkedExpression -> conditionalExpr.getElseExpr
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Option.when(isNullLiteral(conditionalExpr.getElseExpr) && !isNullLiteral(conditionalExpr.getThenExpr)) {
              checkedExpression -> conditionalExpr.getThenExpr
            }
          )
      )

  private def collectionNullEmptyBranches(binaryExpr: BinaryExpr): Option[(Expression, String)] =
    Option
      .when(isStandaloneLogicalExpression(binaryExpr)) {
        binaryExpr.getOperator match
          case BinaryExpr.Operator.OR =>
            for
              checkedExpression <- nullComparedExpression(binaryExpr.getLeft, BinaryExpr.Operator.EQUALS)
              emptyReceiver     <- emptyReceiver(binaryExpr.getRight, negated = false)
              if sameExpression(checkedExpression, emptyReceiver)
            yield checkedExpression -> "CollectionUtil.isEmpty"
          case BinaryExpr.Operator.AND =>
            for
              checkedExpression <- nullComparedExpression(binaryExpr.getLeft, BinaryExpr.Operator.NOT_EQUALS)
              emptyReceiver     <- emptyReceiver(binaryExpr.getRight, negated = true)
              if sameExpression(checkedExpression, emptyReceiver)
            yield checkedExpression -> "CollectionUtil.notNullAndEmpty"
          case _ =>
            None
      }
      .flatten

  private def emptyReceiver(expression: Expression, negated: Boolean): Option[Expression] =
    val candidateExpression =
      if negated then
        unwrapExpression(expression) match
          case unaryExpr: UnaryExpr if unaryExpr.getOperator == UnaryExpr.Operator.LOGICAL_COMPLEMENT =>
            Some(unaryExpr.getExpression)
          case _ =>
            None
      else Some(expression)

    candidateExpression.flatMap { candidate =>
      unwrapExpression(candidate) match
        case methodCallExpr: MethodCallExpr
            if methodCallExpr.getNameAsString == "isEmpty" &&
              methodCallExpr.getArguments.isEmpty &&
              methodCallExpr.getScope.isPresent =>
          Some(methodCallExpr.getScope.get)
        case _ =>
          None
    }
  end emptyReceiver

  private def isStandaloneLogicalExpression(expression: Expression): Boolean =
    expression.getParentNode.toScala match
      case Some(_: EnclosedExpr) =>
        expression.getParentNode.toScala.flatMap(_.getParentNode.toScala) match
          case Some(parentBinaryExpr: BinaryExpr)
              if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
            false
          case _ =>
            true
      case Some(parentBinaryExpr: BinaryExpr)
          if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
        false
      case _ =>
        true

  private def isNameCallOnExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "name" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toScala.exists(scope => sameExpression(scope, checkedExpression))
      case _ =>
        false

  private def enumValueOfCall(expression: Expression, checkedExpression: Expression): Option[String] =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "valueOf" &&
            methodCallExpr.getArguments.size() == 1 &&
            methodCallExpr.getScope.isPresent &&
            isNameCallOnExpression(methodCallExpr.getArgument(0), checkedExpression) =>
        Some(methodCallExpr.getScope.get.toString)
      case _ =>
        None

  private def singleLambdaParameterName(lambdaExpr: LambdaExpr): Option[String] =
    Option.when(lambdaExpr.getParameters.size() == 1)(lambdaExpr.getParameter(0).getNameAsString)

  private def isParameterReference(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case nameExpr: NameExpr => nameExpr.getNameAsString == parameterName
      case _                  => false

  private def fieldAccessOnParameter(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        fieldAccessExpr.getScope match
          case scopeNameExpr: NameExpr => scopeNameExpr.getNameAsString == parameterName
          case _                       => false
      case _ =>
        false

  private def helperCallOnExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getArguments.size() == 1 && sameExpression(methodCallExpr.getArgument(0), checkedExpression)
      case _ => false

  private def nullLiftLambda(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr =>
        singleLambdaParameterName(lambdaExpr).exists(parameterName =>
          lambdaBodyExpression(lambdaExpr).exists(body =>
            fieldAccessOnParameter(body, parameterName) ||
              helperCallOnParameter(body, parameterName)
          )
        )
      case methodReferenceExpr: MethodReferenceExpr =>
        methodReferenceExpr.getIdentifier.nonEmpty
      case _ =>
        false

  private def helperCallOnParameter(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getArguments.size() == 1 && isParameterReference(methodCallExpr.getArgument(0), parameterName)
      case _ =>
        false

  private def optionalChainSource(methodCallExpr: MethodCallExpr): Option[Expression] =
    val chain           = methodCallScopeChain(methodCallExpr)
    val ofNullableCalls = chain.filter(_.getNameAsString == "ofNullable")
    Option.when(ofNullableCalls.size == 1 && ofNullableCalls.head.getArguments.size() == 1)(
      ofNullableCalls.head.getArgument(0)
    )

  private def exactOptionalChain(methodCallExpr: MethodCallExpr, expectedMethodNames: Set[String]): Boolean =
    methodCallScopeChain(methodCallExpr).map(_.getNameAsString).toSet == expectedMethodNames

  private def optionalSingleMapArgument(methodCallExpr: MethodCallExpr): Option[Expression] =
    val chain    = methodCallScopeChain(methodCallExpr)
    val mapCalls = chain.filter(_.getNameAsString == "map")
    Option.when(mapCalls.size == 1 && mapCalls.head.getArguments.size() == 1)(mapCalls.head.getArgument(0))

  private def nullUtilsOptionalMatch(methodCallExpr: MethodCallExpr): Option[NullLiftMatch] =
    Option
      .when(
        methodCallExpr.getNameAsString == "orElse" &&
          methodCallExpr.getArguments.size() == 1 &&
          isNullLiteral(methodCallExpr.getArgument(0)) &&
          exactOptionalChain(methodCallExpr, Set("orElse", "map", "ofNullable"))
      )(methodCallExpr)
      .flatMap { orElseCall =>
        for
          sourceExpression <- optionalChainSource(orElseCall)
          mapArgument      <- optionalSingleMapArgument(orElseCall)
          if nullLiftLambda(mapArgument)
        yield NullLiftMatch(orElseCall, sourceExpression)
      }

  private def enumConverterOptionalMatch(methodCallExpr: MethodCallExpr): Option[EnumConverterMatch] =
    Option
      .when(
        methodCallExpr.getNameAsString == "orElse" &&
          methodCallExpr.getArguments.size() == 1 &&
          isNullLiteral(methodCallExpr.getArgument(0)) &&
          exactOptionalChain(methodCallExpr, Set("orElse", "map", "ofNullable"))
      )(methodCallExpr)
      .flatMap { orElseCall =>
        for
          sourceExpression <- optionalChainSource(orElseCall)
          mapArgument      <- optionalSingleMapArgument(orElseCall)
          lambdaExpr <- unwrapExpression(mapArgument) match
            case lambdaExpr: LambdaExpr => Some(lambdaExpr)
            case _                      => None
          parameterName   <- singleLambdaParameterName(lambdaExpr)
          lambdaBody      <- lambdaBodyExpression(lambdaExpr)
          targetEnumOwner <- enumValueOfCall(lambdaBody, new NameExpr(parameterName))
        yield EnumConverterMatch(orElseCall, sourceExpression, targetEnumOwner)
      }

  private def safeListOptionalMatch(methodCallExpr: MethodCallExpr): Option[SafeListMatch] =
    Option
      .when(
        methodCallExpr.getNameAsString == "orElse" &&
          methodCallExpr.getArguments.size() == 1 &&
          isListOfCall(methodCallExpr.getArgument(0)) &&
          exactOptionalChain(methodCallExpr, Set("orElse", "ofNullable"))
      )(methodCallExpr)
      .flatMap { orElseCall =>
        optionalChainSource(orElseCall).map(sourceExpression => SafeListMatch(orElseCall, sourceExpression))
      }

  private def enumConverterConditionalMatch(conditionalExpr: ConditionalExpr): Option[EnumConverterMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nullBranch, nonNullBranch) =>
      enumValueOfCallInExpression(nonNullBranch, checkedExpression).map(targetEnumOwner =>
        EnumConverterMatch(
          conditionalExpr,
          checkedExpression,
          targetEnumOwner,
          Option.unless(isNullLiteral(nullBranch))(nullBranch)
        )
      )
    }

  private def enumValueOfCallInExpression(expression: Expression, checkedExpression: Expression): Option[String] =
    unwrapExpression(expression)
      .findAll(classOf[MethodCallExpr])
      .asScala
      .toSeq
      .flatMap(methodCallExpr => enumValueOfCall(methodCallExpr, checkedExpression))
      .headOption

  private def enumValueOfCallInStatement(statement: Statement, checkedExpression: Expression): Option[String] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumValueOfCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala.flatMap(enumValueOfCallInExpression(_, checkedExpression))
      case _ =>
        None

  private def enumConverterValueOfNullableSource(methodCallExpr: MethodCallExpr): Option[(Expression, String)] =
    Option.when(
      methodCallExpr.getNameAsString == "valueOfNullable" &&
        methodCallExpr.getArguments.size() >= 2 &&
        methodCallExpr.getScope.toScala.exists(scope =>
          scope.toString == "EnumConverter" || scope.toString.endsWith(".EnumConverter")
        )
    ) {
      methodCallExpr.getArgument(0) -> methodCallExpr.getArgument(1).toString.stripSuffix(".class")
    }

  private def enumConverterValueOfNullableCallInExpression(
      expression: Expression,
      checkedExpression: Expression
  ): Option[(MethodCallExpr, String)] =
    unwrapExpression(expression)
      .findAll(classOf[MethodCallExpr])
      .asScala
      .toSeq
      .flatMap { methodCallExpr =>
        enumConverterValueOfNullableSource(methodCallExpr).flatMap { case (sourceExpression, targetEnumOwner) =>
          Option.when(sameExpression(sourceExpression, checkedExpression))(methodCallExpr -> targetEnumOwner)
        }
      }
      .headOption

  private def enumConverterValueOfNullableCallInStatement(
      statement: Statement,
      checkedExpression: Expression
  ): Option[(MethodCallExpr, String)] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumConverterValueOfNullableCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toScala.flatMap(enumConverterValueOfNullableCallInExpression(_, checkedExpression))
      case _ =>
        None

  private def singleThenStatement(ifStmt: IfStmt): Option[Statement] =
    ifStmt.getThenStmt match
      case blockStmt: BlockStmt =>
        Option.when(blockStmt.getStatements.size() == 1)(blockStmt.getStatement(0))
      case statement =>
        Some(statement)

  private def redundantEnumConverterNullGuardMatch(ifStmt: IfStmt): Option[RedundantEnumConverterNullGuardMatch] =
    Option.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement         <- singleThenStatement(guardedIfStmt)
        _                 <- enumConverterValueOfNullableCallInStatement(statement, checkedExpression)
      yield RedundantEnumConverterNullGuardMatch(guardedIfStmt, checkedExpression)
    }

  private def redundantEnumConverterNullGuardMatch(
      conditionalExpr: ConditionalExpr
  ): Option[RedundantEnumConverterNullGuardMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, _, nonNullBranch) =>
      enumConverterValueOfNullableCallInExpression(nonNullBranch, checkedExpression).map(_ =>
        RedundantEnumConverterNullGuardMatch(conditionalExpr, checkedExpression)
      )
    }

  private def enumConverterIfGuardMatch(ifStmt: IfStmt): Option[EnumConverterMatch] =
    Option.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement         <- singleThenStatement(guardedIfStmt)
        targetEnumOwner   <- enumValueOfCallInStatement(statement, checkedExpression)
      yield EnumConverterMatch(guardedIfStmt, checkedExpression, targetEnumOwner)
    }

  private def notNullEnumConverterNullableMatch(
      methodCallExpr: MethodCallExpr,
      memo: JavaLintSemanticMemo
  ): Option[NotNullEnumConverterNullableMatch] =
    for
      (sourceExpression, targetEnumOwner) <- enumConverterValueOfNullableSource(methodCallExpr)
      proven                              <- provenNonNullOf(memo, sourceExpression)
    yield NotNullEnumConverterNullableMatch(methodCallExpr, sourceExpression, targetEnumOwner, proven.originLabels)

  private def provenNonNullOf(
      memo: JavaLintSemanticMemo,
      expression: Expression
  ): Option[NullProvenance.ProvenNonNull] =
    memo.provenanceOf(expression) match
      case proven: NullProvenance.ProvenNonNull => Some(proven)
      case NullProvenance.NotProven             => None

  private def resolvedEnumDeclaration(expression: Expression): Option[(String, Set[String])] =
    for
      resolvedType <- Try(expression.calculateResolvedType()).toOption
      if resolvedType.isReferenceType
      declaration <- resolvedType.asReferenceType().getTypeDeclaration.toScala
      if declaration.isEnum
    yield (declaration.getQualifiedName, declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet)

  private final case class EnumConstantAccess(
      constantName: String,
      typeName: String,
      typeConstants: Set[String]
  )

  private def enumConstantAccess(expression: Expression): Option[EnumConstantAccess] =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        for
          resolvedConstant <- Try(fieldAccessExpr.resolve()).toOption.collect {
            case enumConstant: ResolvedEnumConstantDeclaration => enumConstant
          }
          resolvedType <- Try(fieldAccessExpr.calculateResolvedType()).toOption
          if resolvedType.isReferenceType
          declaration <- resolvedType.asReferenceType().getTypeDeclaration.toScala
          if declaration.isEnum
        yield EnumConstantAccess(
          constantName = resolvedConstant.getName,
          typeName = declaration.getQualifiedName,
          typeConstants = declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet
        )
      case _ => None

  private def identitySwitchArm(entry: SwitchEntry): Option[(String, Expression)] =
    val labels = entry.getLabels.asScala.toSeq
    for
      _         <- Option.unless(entry.isDefault)(())
      _         <- Option.when(entry.getGuard.isEmpty)(())
      label     <- Option.when(labels.sizeIs == 1)(labels.head)
      labelName <- Option(label).collect { case nameExpr: NameExpr => nameExpr.getNameAsString }
      statements = entry.getStatements.asScala.toSeq
      expression <- Option
        .when(statements.sizeIs == 1) {
          statements.head match
            case expressionStmt: ExpressionStmt => Some(expressionStmt.getExpression)
            case returnStmt: ReturnStmt         => returnStmt.getExpression.toScala
            case _                              => None
        }
        .flatten
    yield (labelName, expression)

  private final case class SameNameEnumSwitchMatch(
      lineNode: Node,
      selector: Expression,
      sourceTypeName: String,
      targetTypeName: String
  )

  private def sameNameEnumSwitchMatch(
      lineNode: Node,
      selector: Expression,
      entries: Seq[SwitchEntry]
  ): Option[SameNameEnumSwitchMatch] =
    val armOptions = entries.map(identitySwitchArm)
    for
      (sourceTypeName, sourceConstants) <- resolvedEnumDeclaration(selector)
      arms <- Option.when(armOptions.nonEmpty && armOptions.forall(_.isDefined))(armOptions.flatten)
      _    <- Option.when(arms.map(_._1).toSet == sourceConstants && arms.size == sourceConstants.size)(())
      targets = arms.flatMap((_, expression) => enumConstantAccess(expression))
      _ <- Option.when(targets.sizeIs == arms.size)(())
      targetTypes = targets.map(_.typeName).distinct
      targetType <- Option.when(targetTypes.sizeIs == 1)(targetTypes.head)
      // every arm maps case X -> Target.X with identical constant names
      _ <- Option
        .when(arms.zip(targets).forall { case ((labelName, _), target) => labelName == target.constantName })(())
      targetConstants = targets.head.typeConstants
      // mandatory constant-set equality: genuine translation vocabularies are never flagged
      _ <- Option.when(sourceConstants == targetConstants)(())
    yield SameNameEnumSwitchMatch(lineNode, selector, sourceTypeName, targetType)
  end sameNameEnumSwitchMatch

  private def nullSensitiveBinaryExpression(binaryExpr: BinaryExpr): Option[Expression] =
    Option
      .when(Set(BinaryExpr.Operator.EQUALS, BinaryExpr.Operator.NOT_EQUALS).contains(binaryExpr.getOperator)) {
        if isNullLiteral(binaryExpr.getLeft) then Some(binaryExpr.getRight)
        else if isNullLiteral(binaryExpr.getRight) then Some(binaryExpr.getLeft)
        else None
      }
      .flatten

  private def nullSensitiveCallArgument(methodCallExpr: MethodCallExpr): Option[Expression] =
    val scopeText     = methodCallExpr.getScope.toScala.map(_.toString).getOrElse("")
    val argumentCount = methodCallExpr.getArguments.size()
    val name          = methodCallExpr.getNameAsString
    val nullSensitive =
      (name == "ofNullable" && scopeText == "Optional" && argumentCount == 1) ||
        (Set("isNull", "nonNull").contains(name) && scopeText == "Objects" && argumentCount == 1) ||
        (name == "requireNonNullElse" && scopeText == "Objects" && argumentCount == 2)
    Option.when(nullSensitive)(methodCallExpr.getArgument(0))

  // if-throw null checks are owned by no-annotation-owned-validation; lambda slices are owned by its validation-lambda scan
  private def ownedByAnnotationOwnedValidation(node: Node): Boolean =
    insideThrowingIfCondition(node) || insideValidationLambda(node)

  private def insideThrowingIfCondition(node: Node): Boolean =
    node.getParentNode.toScala match
      case Some(ifStmt: IfStmt) =>
        containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toScala.exists(containsThrowStatement)
      case Some(parentExpression: Expression) => insideThrowingIfCondition(parentExpression)
      case _                                  => false

  private def insideValidationLambda(node: Node): Boolean =
    node.findAncestor(classOf[LambdaExpr]).toScala.exists { lambdaExpr =>
      lambdaOwningMethodName(lambdaExpr).exists(validationLambdaMethodNames.contains)
    }

  private def nullLiftConditionalMatch(conditionalExpr: ConditionalExpr): Option[NullLiftMatch] =
    nullableConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nonNullBranch) =>
      Option.when(
        fieldAccessOnCheckedExpression(nonNullBranch, checkedExpression) ||
          helperCallOnExpression(nonNullBranch, checkedExpression)
      )(
        NullLiftMatch(conditionalExpr, checkedExpression)
      )
    }

  private def fieldAccessOnCheckedExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr => sameExpression(fieldAccessExpr.getScope, checkedExpression)
      case _ =>
        false

  private def safeListConditionalMatch(conditionalExpr: ConditionalExpr): Option[SafeListMatch] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Option.when(
          isListOfCall(conditionalExpr.getThenExpr) && sameExpression(conditionalExpr.getElseExpr, checkedExpression)
        ) {
          SafeListMatch(conditionalExpr, checkedExpression)
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Option.when(
              isListOfCall(conditionalExpr.getElseExpr) && sameExpression(
                conditionalExpr.getThenExpr,
                checkedExpression
              )
            ) {
              SafeListMatch(conditionalExpr, checkedExpression)
            }
          )
      )

  private def resolvedExpressionTypeDescription(expression: Expression): Option[String] =
    Try(expression.calculateResolvedType()).toOption.map(resolvedType =>
      Try(resolvedType.describe()).toOption.getOrElse(resolvedType.toString)
    )

  private def looksLikeCollectionTypeDescription(typeDescription: String): Boolean =
    val rawType = rawTypeName(typeDescription)
    rawType.endsWith("Collection") ||
    rawType.endsWith("List") ||
    rawType.endsWith("Set") ||
    rawType.endsWith("ArrayList") ||
    rawType.endsWith("LinkedList") ||
    rawType.endsWith("HashSet") ||
    rawType.endsWith("LinkedHashSet") ||
    rawType.endsWith("TreeSet")

  private def looksLikeListTypeDescription(typeDescription: String): Boolean =
    val rawType = rawTypeName(typeDescription)
    rawType.endsWith("List") || rawType.endsWith("ArrayList") || rawType.endsWith("LinkedList")

  private def cacheReceiverNames(fileIndex: JavaLintFileIndex): Set[String] =
    fileIndex.fieldDeclarations.flatMap { fieldDeclaration =>
      Option
        .when(rawTypeText(fieldDeclaration.getElementType.asString) == "Cache") {
          fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString)
        }
        .getOrElse(Nil)
    }.toSet

  private def isCacheGetCall(methodCallExpr: MethodCallExpr, fileIndex: JavaLintFileIndex): Boolean =
    methodCallExpr.getNameAsString == "get" &&
      methodCallExpr.getArguments.size() == 2 &&
      (
        methodCallExpr.getScope.toScala
          .flatMap(resolvedExpressionTypeDescription)
          .exists(typeDescription => rawTypeText(typeDescription) == "Cache") ||
          directReceiverName(methodCallExpr).exists(cacheReceiverNames(fileIndex).contains)
      )

  private def expressionReturnsNull(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NullLiteralExpr => true
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "orElse" &&
        methodCallExpr.getArguments.size() == 1 &&
        isNullLiteral(methodCallExpr.getArgument(0))
      case _ =>
        false

  private def lambdaReturnsNull(lambdaExpr: LambdaExpr): Boolean =
    lambdaExpr.getBody match
      case expressionStmt: ExpressionStmt =>
        expressionReturnsNull(expressionStmt.getExpression)
      case blockStmt: BlockStmt =>
        blockStmt
          .findAll(classOf[ReturnStmt])
          .asScala
          .exists(returnStmt => returnStmt.getExpression.toScala.exists(expressionReturnsNull))
      case _ =>
        false

  private def enumConverterFinding(context: JavaLintContext, matchResult: EnumConverterMatch): LintFinding =
    val replacement = matchResult.defaultExpression match
      case Some(defaultExpression) =>
        s"EnumConverter.valueOfNullable(${matchResult.sourceExpression}, ${matchResult.targetEnumOwner}.class, $defaultExpression)"
      case None =>
        s"EnumConverter.valueOfNullable(${matchResult.sourceExpression}, ${matchResult.targetEnumOwner}.class)"
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-enumconverter-nullable-same-name",
      message = s"nullable same-name enum conversion can use $replacement"
    )

  private def redundantEnumConverterNullGuardFinding(
      context: JavaLintContext,
      matchResult: RedundantEnumConverterNullGuardMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-redundant-enumconverter-null-check",
      message =
        s"EnumConverter.valueOfNullable already handles null for ${matchResult.sourceExpression}; remove the outer null check"
    )

  private def notNullEnumConverterNullableFinding(
      context: JavaLintContext,
      matchResult: NotNullEnumConverterNullableMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-enumconverter-nullable-for-notnull",
      message =
        s"${matchResult.sourceExpression} is proven non-null from ${matchResult.originLabels.mkString("; ")}; " +
          s"use ${matchResult.targetEnumOwner}.valueOf(${matchResult.sourceExpression}.name())"
    )

  private def nullLiftFinding(context: JavaLintContext, matchResult: NullLiftMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-nullutils-null-lift",
      message = s"nullable single-transform lift can use NullUtils.orElseNull(${matchResult.sourceExpression}, ...)"
    )

  private def collectionNullEmptyFinding(
      context: JavaLintContext,
      matchResult: CollectionNullEmptyMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-collectionutil-null-empty-check",
      message =
        s"standalone collection null/empty check can use ${matchResult.preferMethod}(${matchResult.collectionExpression})"
    )

  private def safeListFinding(context: JavaLintContext, matchResult: SafeListMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-collectionutil-safe-list",
      message = s"nullable list defaulting to List.of() can use CollectionUtil.safeList(${matchResult.listExpression})"
    )

  private def sameNameEnumConversionFinding(
      context: JavaLintContext,
      matchResult: SameNameEnumSwitchMatch,
      semanticMemoOpt: Option[JavaLintSemanticMemo]
  ): LintFinding =
    val sourceSimple   = matchResult.sourceTypeName.split('.').lastOption.getOrElse(matchResult.sourceTypeName)
    val targetSimple   = matchResult.targetTypeName.split('.').lastOption.getOrElse(matchResult.targetTypeName)
    val selectorProven = semanticMemoOpt.exists(memo => provenNonNullOf(memo, matchResult.selector).isDefined)
    val recommendation =
      if selectorProven then s"the selector is proven non-null; use ${targetSimple}.valueOf(<selector>.name()) directly"
      else
        s"use ${targetSimple}.valueOf(<selector>.name()) for proven non-null sources or EnumConverter.valueOfNullable(<selector>, ${targetSimple}.class) for genuinely nullable sources"

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-same-name-enum-conversion",
      message = s"same-name enum identity switch $sourceSimple -> $targetSimple; $recommendation"
    )

  private def redundantNullabilityFinding(
      context: JavaLintContext,
      lineNode: Node,
      checkedExpression: Expression,
      proven: NullProvenance.ProvenNonNull
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(lineNode),
      rule = "no-redundant-nullability-on-proven-notnull",
      message =
        s"redundant null handling: '$checkedExpression' is proven non-null from ${proven.originLabels.mkString("; ")}; " +
          "remove this null/default handling"
    )
end NullabilityRules
