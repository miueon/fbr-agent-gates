package com.mylocal.linter
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  EnumDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  Parameter,
  TypeDeclaration
}
import com.github.javaparser.ast.expr.{
  AssignExpr,
  BinaryExpr,
  CastExpr,
  ConditionalExpr,
  EnclosedExpr,
  Expression,
  FieldAccessExpr,
  LambdaExpr,
  LiteralExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr,
  NullLiteralExpr,
  ObjectCreationExpr,
  PatternExpr,
  RecordPatternExpr,
  StringLiteralExpr,
  SwitchExpr,
  TextBlockLiteralExpr,
  ThisExpr,
  TypePatternExpr,
  UnaryExpr
}
import com.github.javaparser.ast.stmt.{
  BlockStmt,
  CatchClause,
  ExpressionStmt,
  IfStmt,
  ReturnStmt,
  Statement,
  SwitchEntry,
  SwitchStmt,
  ThrowStmt
}
import com.github.javaparser.resolution.declarations.{ResolvedEnumConstantDeclaration, ResolvedValueDeclaration}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

import scala.jdk.CollectionConverters.*

final case class EnumConverterMatch(
    lineNode: Node,
    sourceExpression: Expression,
    targetEnumOwner: String,
    defaultExpression: Maybe[Expression] = Absent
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

final case class InjectedFieldNullGuardMatch(
    lineNode: Node,
    fieldName: String,
    checkedExpression: Expression
)

final case class RedundantBlankHelperMatch(
    lineNode: Node,
    methodName: String,
    parameterName: String
)

final case class CatchReturnNullMatch(
    lineNode: Node,
    methodName: String,
    caughtTypeName: String
)

final case class ExceptionBranchReturnMatch(
    lineNode: Node,
    methodName: String,
    caughtTypeName: String,
    returnedExpression: Expression
)

final case class CatchLogRethrowMatch(
    lineNode: Node,
    methodName: String,
    caughtTypeName: String
)

final case class ManualBlankCheckMatch(
    lineNode: Node,
    checkedExpression: Expression
)

final case class BoundaryExceptionCodeMatch(
    lineNode: Node,
    exceptionType: String
)

final case class RepeatedDecodeMatch(
    lineNode: Node,
    decodeCallText: String,
    firstDecodeLine: Int
)

object NullabilityRules:
  val boundaryExceptionTypesWithExplicitCode = Set(
    "core.framework.web.exception.BadRequestException",
    "core.framework.web.exception.NotFoundException",
    "core.framework.web.exception.ConflictException",
    "core.framework.web.exception.ForbiddenException"
  )
  val scanPublicOrDomainNullReturn: RuleScan = (context, fileIndex, _) =>
    fileIndex.returnStatements.collect {
      case returnStmt
          if returnStmt.getExpression.toMaybe.exists(_.isInstanceOf[NullLiteralExpr]) &&
            publicOrDomainNullReturnMethod(returnStmt).exists(isPublicOrDomainNullReturnable(context, _)) =>
        val methodName =
          publicOrDomainNullReturnMethod(returnStmt).map(_.getNameAsString).getOrElse("<unknown>")
        LintFinding(
          file = context.displayPath,
          line = lineOf(returnStmt),
          rule = "NO_PUBLIC_OR_DOMAIN_NULL_RETURN",
          message =
            s"method '$methodName' returns null; prefer Optional, Either, or a real value contract (only classes named `*WebServiceImpl` are exempt)"
        )
    }

  val scanNoInjectedFieldNullGuard: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap(injectedFieldNullGuardMatch(_, method))
        }
      }
      .map(injectedFieldNullGuardFinding(context, _))
      .distinctBy(finding => (finding.line, finding.message))

  val noInjectedFieldNullGuardApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoRedundantBlankHelper: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap(noRedundantBlankHelperMatch)
      .map(noRedundantBlankHelperFinding(context, _))

  val noRedundantBlankHelperApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanCatchReturnNull: RuleScan = (context, fileIndex, _) =>
    val reportedElsewhere = publicOrDomainNullReturnLines(context, fileIndex)
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[CatchClause]).asScala.toSeq.flatMap(catchReturnNullMatch(_, method))
        }
      }
      .filterNot(matchResult => reportedElsewhere.contains(lineOf(matchResult.lineNode)))
      .map(catchReturnNullFinding(context, _))

  val catchReturnNullApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanExceptionBranchReturn: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[CatchClause]).asScala.toSeq.flatMap(exceptionBranchReturnMatch(_, method))
        }
      }
      .map(exceptionBranchReturnFinding(context, _))

  val exceptionBranchReturnApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanCatchLogRethrow: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[CatchClause]).asScala.toSeq.flatMap(catchLogRethrowMatch(_, method))
        }
      }
      .map(catchLogRethrowFinding(context, _))

  val catchLogRethrowApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanManualBlankCheck: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[BinaryExpr]).asScala.toSeq.flatMap(manualBlankCheckMatch(_))
        }
      }
      .map(manualBlankCheckFinding(context, _))

  val manualBlankCheckApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanBoundaryExceptionExplicitErrorCode: RuleScan = (context, fileIndex, _) =>
    val resolution = annotationNameResolution(fileIndex.compilationUnit)
    fileIndex.compilationUnit
      .findAll(classOf[ObjectCreationExpr])
      .asScala
      .toSeq
      .flatMap(objectCreation =>
        boundaryExceptionCodeMatch(objectCreation, resolution).map(boundaryExceptionCodeFinding(context, _)).toChunk
      )

  val boundaryExceptionExplicitErrorCodeApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanRepeatedDecodeInMethod: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          repeatedDecodeMatches(body.findAll(classOf[MethodCallExpr]).asScala.toSeq)
        }
      }
      .map(repeatedDecodeFinding(context, _))

  val repeatedDecodeInMethodApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanDbPrimaryKeyNoNotNull: RuleScan = (context, fileIndex, _) =>
    val resolution = annotationNameResolution(fileIndex.compilationUnit)
    fileIndex.fieldDeclarations.flatMap { fieldDeclaration =>
      val resolvedNames   = resolution.resolveAll(fieldDeclaration.getAnnotations.asScala.toSeq)
      val validationNames = resolvedNames.filter(ownedValidationAnnotations.contains)
      Maybe
        .when(resolvedNames.contains("core.framework.db.PrimaryKey") && validationNames.nonEmpty)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "db-primary-key-no-not-null",
            message =
              s"database primary key field '${fieldDeclaration.getVariable(0).getNameAsString}' must not carry validation annotation(s) ${validationNames.map(_.split('.').last).toSeq.sorted.mkString(", ")}; core-ng treats primary keys separately"
          )
        )
        .toChunk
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
      methodBody(method).toChunk.flatMap { body =>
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
      methodBody(method).toChunk.flatMap { body =>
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
    semanticMemoOpt.toChunk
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
        methodBody(method).toChunk.flatMap { body =>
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

  val scanNoOptionalFieldOrParameter: RuleScan = (context, fileIndex, _) =>
    val fieldFindings = fileIndex.fieldDeclarations.flatMap { fieldDeclaration =>
      Maybe
        .when(isOptionalType(fieldDeclaration.getElementType.asString) && !hasSuppressionEscape(fieldDeclaration)) {
          fieldDeclaration.getVariables.asScala.toSeq.map { variable =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(fieldDeclaration),
              rule = "no-optional-field-or-parameter",
              message =
                s"field '${variable.getNameAsString}' has type 'Optional'; Optional<T> is a return type only — fields and parameters use the domain type directly (a @SuppressWarnings escape hatch on the declaration is the only allowance)"
            )
          }
        }
        .getOrElse(Nil)
    }
    val parameterFindings = fileIndex.compilationUnit.findAll(classOf[Parameter]).asScala.toSeq.flatMap { parameter =>
      Maybe
        .when(isOptionalType(parameter.getType.asString) && !hasSuppressionEscape(parameter)) {
          Seq(
            LintFinding(
              file = context.displayPath,
              line = lineOf(parameter),
              rule = "no-optional-field-or-parameter",
              message =
                s"parameter '${parameter.getNameAsString}' has type 'Optional'; Optional<T> is a return type only — parameters use the domain type directly (a @SuppressWarnings escape hatch on the declaration is the only allowance)"
            )
          )
        }
        .getOrElse(Nil)
    }
    fieldFindings ++ parameterFindings

  val noOptionalFieldOrParameterApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoDefaultOnExhaustiveSwitch: RuleScan = (context, fileIndex, _) =>
    val switchExprs = fileIndex.compilationUnit.findAll(classOf[SwitchExpr]).asScala.toSeq.map { switchExpr =>
      (switchExpr.getSelector, switchExpr.getEntries.asScala.toSeq)
    }
    val switchStmts = fileIndex.compilationUnit.findAll(classOf[SwitchStmt]).asScala.toSeq.map { switchStmt =>
      (switchStmt.getSelector, switchStmt.getEntries.asScala.toSeq)
    }
    (switchExprs ++ switchStmts).flatMap { case (selector, entries) =>
      entries.filter(_.isDefault).flatMap { defaultEntry =>
        closedSwitchConstants(selector, fileIndex).toChunk.flatMap { closedConstants =>
          val covered = coveredSwitchLabels(entries)
          Maybe
            .when(closedConstants.nonEmpty && closedConstants.subsetOf(covered)) {
              LintFinding(
                file = context.displayPath,
                line = lineOf(defaultEntry),
                rule = "no-default-on-exhaustive-switch",
                message =
                  "switch covers every case of a closed enum/sealed type exhaustively; the 'default' branch discards compiler exhaustiveness — delete it so a new variant breaks the build (a default on a genuinely open or partially covered switch is allowed)"
              )
            }
            .toChunk
        }
      }
    }

  val noDefaultOnExhaustiveSwitchApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanEnumValueOfNameTotality: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      Maybe
        .when(call.getNameAsString == "valueOf" && call.getArguments.size() == 1) {
          unwrapExpression(call.getArgument(0)) match
            case nameCall: MethodCallExpr if nameCall.getNameAsString == "name" && nameCall.getArguments.isEmpty =>
              nameCall.getScope.toMaybe.toChunk.flatMap { sourceExpression =>
                for
                  (sourceName, sourceConstants) <- sourceEnumConstants(sourceExpression, fileIndex).toChunk
                  (targetName, targetConstants) <- valueOfTargetEnumConstants(call, fileIndex).toChunk
                  missingConstants = sourceConstants.diff(targetConstants)
                  if missingConstants.nonEmpty
                yield LintFinding(
                  file = context.displayPath,
                  line = lineOf(call),
                  rule = "enum-valueof-name-totality",
                  message =
                    s"'$targetName.valueOf($sourceName.name())' is not total: source constants ${missingConstants.toSeq.sorted.mkString(", ")} have no same-name constant in '$targetName'; replace the name bridge with an explicit per-constant mapping (identical-name vocabularies remain allowed)"
                )
              }
            case _ => Nil
        }
        .getOrElse(Nil)
    }

  val enumValueOfNameTotalityApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoRedundantNullabilityOnProvenNotNull: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk
      .flatMap { memo =>
        fileIndex.methodDeclarations.flatMap { method =>
          methodBody(method).toChunk.flatMap { body =>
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
      methodBody(method).toChunk.flatMap { body =>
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
      methodBody(method).toChunk.flatMap { body =>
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
      methodBody(method).toChunk.flatMap { body =>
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

  private def publicOrDomainNullReturnMethod(returnStmt: ReturnStmt): Maybe[MethodDeclaration] =
    returnStmt.findAncestor(classOf[MethodDeclaration]).toMaybe

  private def isPublicOrDomainNullReturnable(context: JavaLintContext, method: MethodDeclaration): Boolean =
    val isDomainPath = context.displayPath.contains("/domain/") || context.displayPath.contains("""\domain\""")
    val isMainPath   = context.displayPath.contains("/src/main/") || context.displayPath.contains("""\src\main\""")
    val inWebServiceImpl = method
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .exists(_.getNameAsString.endsWith("WebServiceImpl"))
    !inWebServiceImpl && ((isMainPath && method.isPublic) || isDomainPath)

  // catch-return-null yields every line NO_PUBLIC_OR_DOMAIN_NULL_RETURN already reports, so the two never double-fire
  private def publicOrDomainNullReturnLines(context: JavaLintContext, fileIndex: JavaLintFileIndex): Set[Int] =
    fileIndex.returnStatements
      .filter(returnStmt => returnStmt.getExpression.toMaybe.exists(_.isInstanceOf[NullLiteralExpr]))
      .filter(returnStmt =>
        publicOrDomainNullReturnMethod(returnStmt).exists(isPublicOrDomainNullReturnable(context, _))
      )
      .map(lineOf)
      .toSet

  private def declaringInjectedFields(method: MethodDeclaration): Map[String, FieldDeclaration] =
    method
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .map { declaringClass =>
        declaringClass.getFields.asScala.toSeq
          .filter(field => hasAnnotation(field, "Inject") && !hasAnnotation(field, "Nullable"))
          .filterNot(field => rawTypeText(field.getElementType.asString) == "Optional")
          .flatMap(field => field.getVariables.asScala.toSeq.map(variable => variable.getNameAsString -> field))
          .toMap
      }
      .getOrElse(Map.empty)

  private def injectedFieldNullGuardMatch(
      binaryExpr: BinaryExpr,
      method: MethodDeclaration
  ): Maybe[InjectedFieldNullGuardMatch] =
    for
      checkedExpression <- nullComparedExpression(binaryExpr, BinaryExpr.Operator.EQUALS)
        .orElse(nullComparedExpression(binaryExpr, BinaryExpr.Operator.NOT_EQUALS))
      fieldName     <- directReceiverName(checkedExpression)
      injectedField <- Maybe.fromOption(declaringInjectedFields(method).get(fieldName))
    yield InjectedFieldNullGuardMatch(binaryExpr, fieldName, checkedExpression)

  private def noRedundantBlankHelperMatch(method: MethodDeclaration): Maybe[RedundantBlankHelperMatch] =
    Maybe.when(method.isPrivate)(method).flatMap { privateMethod =>
      for
        body <- methodBody(privateMethod)
        parameterName <- Maybe.when(privateMethod.getParameters.size == 1)(
          privateMethod.getParameter(0).getNameAsString
        )
        returnStmt <- Maybe.when(body.getStatements.size == 1)(body.getStatement(0)).collect {
          case returnStmt: ReturnStmt =>
            returnStmt
        }
        expression <- returnStmt.getExpression.toMaybe
        if isRedundantBlankCheck(expression, parameterName)
      yield RedundantBlankHelperMatch(returnStmt, privateMethod.getNameAsString, parameterName)
    }

  private def isRedundantBlankCheck(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.OR =>
        (isNullCheckOnParameter(binaryExpr.getLeft, parameterName) &&
          isBlankCallOnParameter(binaryExpr.getRight, parameterName)) ||
        (isNullCheckOnParameter(binaryExpr.getRight, parameterName) &&
          isBlankCallOnParameter(binaryExpr.getLeft, parameterName))
      case _ =>
        false

  private def isNullCheckOnParameter(expression: Expression, parameterName: String): Boolean =
    nullComparedExpression(expression, BinaryExpr.Operator.EQUALS).exists(isParameterReference(_, parameterName))

  private def isBlankCallOnParameter(expression: Expression, parameterName: String): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "isBlank" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toMaybe.exists(isParameterReference(_, parameterName))
      case _ =>
        false

  private def caughtTypeName(catchClause: CatchClause): String =
    catchClause.getParameter.getType.asString

  // the nearest enclosing MethodDeclaration of the catch clause must be the very method being scanned, so a catch
  // nested inside a lambda or anonymous class body is never attributed to the outer method
  private def enclosingMethodBeneath(catchClause: CatchClause, boundary: MethodDeclaration): Maybe[MethodDeclaration] =
    catchClause.findAncestor(classOf[MethodDeclaration]).toMaybe.filter(_ == boundary)

  private def catchReturnNullMatch(
      catchClause: CatchClause,
      method: MethodDeclaration
  ): Maybe[CatchReturnNullMatch] =
    val isPrivateNonNullable = !method.isPublic && !hasAnnotation(method, "Nullable")
    for
      _ <- Maybe.when(isPrivateNonNullable && enclosingMethodBeneath(catchClause, method).contains(method))(())
      returnStmt <- Maybe.fromOption(
        catchClause.getBody.getStatements.asScala.toSeq.collectFirst { case returnStmt: ReturnStmt =>
          returnStmt
        }
      )
      expression <- returnStmt.getExpression.toMaybe
      if isNullLiteral(expression)
    yield CatchReturnNullMatch(returnStmt, method.getNameAsString, caughtTypeName(catchClause))

  private def exceptionBranchReturnMatch(
      catchClause: CatchClause,
      method: MethodDeclaration
  ): Maybe[ExceptionBranchReturnMatch] =
    val statements     = catchClause.getBody.getStatements.asScala.toSeq
    val isSingleReturn = statements.sizeIs == 1 && statements.head.isInstanceOf[ReturnStmt]
    for
      returnStmt <- Maybe.when(isSingleReturn)(statements.head).collect { case returnStmt: ReturnStmt => returnStmt }
      expression <- returnStmt.getExpression.toMaybe
      if !isNullLiteral(expression) && isFixedValueExpression(expression)
      caughtType   = caughtTypeName(catchClause)
      caughtSimple = rawTypeText(caughtType)
      if !genericCaughtTypeNames.contains(caughtSimple) &&
        !duplicateKeyExceptionTypes.contains(caughtSimple) &&
        !enclosingMethodBeneath(catchClause, method).exists(_.isPublic)
    yield ExceptionBranchReturnMatch(returnStmt, method.getNameAsString, caughtType, expression)

  private def catchLogRethrowMatch(
      catchClause: CatchClause,
      method: MethodDeclaration
  ): Maybe[CatchLogRethrowMatch] =
    val statements = catchClause.getBody.getStatements.asScala.toSeq
    val caughtName = catchClause.getParameter.getNameAsString
    val ownedByMethod =
      catchClause.findAncestor(classOf[MethodDeclaration]).toMaybe.exists(_.getNameAsString == method.getNameAsString)
    for
      _         <- Maybe.when(statements.sizeIs == 2 && ownedByMethod)(())
      first     <- Maybe.fromOption(statements.headOption).collect { case stmt: ExpressionStmt => stmt }
      logCall   <- Present(first.getExpression).collect { case call: MethodCallExpr => call }
      throwStmt <- Maybe.fromOption(statements.lift(1)).collect { case stmt: ThrowStmt => stmt }
      thrown    <- Present(throwStmt.getExpression)
      if !isErrorCodeBearingLogCall(logCall)
      if thrown.isInstanceOf[NameExpr] && thrown.asInstanceOf[NameExpr].getNameAsString == caughtName
      if !carriesPerCallContext(logCall, caughtName)
    yield CatchLogRethrowMatch(throwStmt, method.getNameAsString, caughtTypeName(catchClause))

  private def isErrorCodeBearingLogCall(call: MethodCallExpr): Boolean =
    val argumentsText      = call.getArguments.asScala.toSeq.map(_.toString).mkString(" ")
    val hasErrorCodeMarker = argumentsText.contains("errorCode") || argumentsText.contains("Markers")
    hasErrorCodeMarker

  private def carriesPerCallContext(call: MethodCallExpr, caughtName: String): Boolean =
    val arguments            = call.getArguments.asScala.toSeq
    val hasThrowableArgument = arguments.exists(argument => argument.toString == caughtName)
    val hasContextArgument = arguments.exists(argument =>
      unwrapExpression(argument) match
        case nameExpr: NameExpr                             => nameExpr.getNameAsString != caughtName
        case _: StringLiteralExpr | _: TextBlockLiteralExpr => false
        case _                                              => true
    )
    (hasContextArgument && !hasThrowableArgument) || (hasThrowableArgument && arguments.size > 1)

  private def manualBlankCheckMatch(binaryExpr: BinaryExpr): Maybe[ManualBlankCheckMatch] =
    if binaryExpr.getOperator != BinaryExpr.Operator.OR then Absent
    else
      val left        = unwrapExpression(binaryExpr.getLeft)
      val right       = unwrapExpression(binaryExpr.getRight)
      val nullChecked = nullComparedExpression(left, BinaryExpr.Operator.EQUALS)
      val blankCall = List(right).collect {
        case call: MethodCallExpr if isSelfIsBlankCall(call) => call
      }.headOption
      for
        checked  <- nullChecked
        call     <- Maybe.fromOption(blankCall)
        receiver <- maybeFromOptional(call.getScope)
        if sameExpression(receiver, checked)
        if isStableReceiver(receiver) && isStableReceiver(checked)
        if isTextReceiver(checked)
        if !insideRedundantBlankHelper(binaryExpr)
      yield ManualBlankCheckMatch(binaryExpr, checked)

  private def isSelfIsBlankCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case call: MethodCallExpr =>
        call.getNameAsString == "isBlank" && call.getArguments.isEmpty && call.getScope.isPresent
      case _ => false

  private def isStableReceiver(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NameExpr                  => true
      case fieldAccess: FieldAccessExpr => isStableScope(fieldAccess.getScope)
      case _                            => false

  private def isStableScope(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NameExpr                  => true
      case _: ThisExpr                  => true
      case fieldAccess: FieldAccessExpr => isStableScope(fieldAccess.getScope)
      case _                            => false

  private def isTextReceiver(expression: Expression): Boolean =
    resolvedExpressionTypeDescription(expression) match
      case Present(description) =>
        val raw = rawTypeText(description)
        raw == "String" || raw == "CharSequence" || raw == "java.lang.String" || raw == "java.lang.CharSequence"
      case Absent => false

  private def insideRedundantBlankHelper(binaryExpr: BinaryExpr): Boolean =
    binaryExpr
      .findAncestor(classOf[MethodDeclaration])
      .toMaybe
      .exists(method =>
        method.isPrivate && method.getParameters.size() == 1 &&
          methodBody(method).exists(_.getStatements.size() == 1)
      )

  private def boundaryExceptionCodeMatch(
      creation: ObjectCreationExpr,
      resolution: AnnotationNameResolution
  ): Maybe[BoundaryExceptionCodeMatch] =
    for
      resolvedType <- resolution.resolve(creation.getType.getNameWithScope)
      _            <- Maybe.when(boundaryExceptionTypesWithExplicitCode.contains(resolvedType))(())
      _            <- Maybe.when(creation.getArguments.size() == 1)(())
    yield BoundaryExceptionCodeMatch(creation, resolvedType)

  private def catchLogRethrowFinding(
      context: JavaLintContext,
      matchResult: CatchLogRethrowMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-catch-log-rethrow",
      message =
        s"catch of ${matchResult.caughtTypeName} in '${matchResult.methodName}' only logs and rethrows the same exception; the framework boundary already logs it - remove the try/catch, or keep it only when it adds an error-code marker, a translated exception or actual handling",
      severity = Severity.Warning
    )

  private def manualBlankCheckFinding(
      context: JavaLintContext,
      matchResult: ManualBlankCheckMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "prefer-strings-isblank",
      message =
        s"manual null-or-isBlank check on '${matchResult.checkedExpression}' can use Strings.isBlank(...); a null-or-isEmpty check is not the same predicate (whitespace-only text is not empty) and is not flagged here"
    )

  private def boundaryExceptionCodeFinding(
      context: JavaLintContext,
      matchResult: BoundaryExceptionCodeMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "boundary-exception-explicit-errorcode",
      message =
        s"${matchResult.exceptionType} constructed with the 1-arg constructor silently defaults its error code; use the constructor with an explicit error code"
    )

  // name, field access, literal or enum constant: a value the catch branch substitutes for the failure
  private def isFixedValueExpression(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NameExpr | _: FieldAccessExpr | _: LiteralExpr | _: CastExpr =>
        true
      case _ =>
        false

  private val genericCaughtTypeNames = Set("Exception", "RuntimeException", "Throwable", "Error")

  // DuplicateKeyException catches are the sanctioned race-handling idiom and return a default on purpose
  private val duplicateKeyExceptionTypes = Set("DuplicateKeyException")

  private val decodeMethodNames = Set("fromJSON", "readValue", "decode", "parse")

  private def decodeCallKey(methodCallExpr: MethodCallExpr): Maybe[String] =
    Maybe
      .when(decodeMethodNames.contains(methodCallExpr.getNameAsString) && methodCallExpr.getArguments.size >= 1)(
        s"${methodCallExpr.getScope.toMaybe.map(_.toString).getOrElse("")}.${methodCallExpr.getNameAsString}(${methodCallExpr.getArguments.asScala.toSeq.map(_.toString).mkString(",")})"
      )
      .filter(_.nonEmpty)

  private def repeatedDecodeMatches(methodCalls: Seq[MethodCallExpr]): Seq[RepeatedDecodeMatch] =
    val (firstSeen, repeated) =
      methodCalls.sortBy(lineOf).foldLeft((Map.empty[String, Int], Nil: List[RepeatedDecodeMatch])) {
        case ((seen, found), methodCallExpr) =>
          decodeCallKey(methodCallExpr) match
            case Present(key) =>
              Maybe.fromOption(seen.get(key)) match
                case Present(firstLine) =>
                  if argumentRootReassignedBetween(methodCallExpr, firstLine) then (seen, found)
                  else (seen, RepeatedDecodeMatch(methodCallExpr, key, firstLine) :: found)
                case Absent =>
                  (seen.updated(key, lineOf(methodCallExpr)), found)
            case Absent =>
              (seen, found)
      }
    repeated.reverse

  private def argumentRootReassignedBetween(methodCallExpr: MethodCallExpr, firstLine: Int): Boolean =
    val roots = methodCallExpr.getArguments.asScala.toSeq.flatMap(argumentRootName(_).toChunk)
    val line  = lineOf(methodCallExpr)
    methodCallExpr
      .findAncestor(classOf[MethodDeclaration])
      .toMaybe
      .map { method =>
        methodBody(method).toChunk.exists { body =>
          body
            .findAll(classOf[AssignExpr])
            .asScala
            .toSeq
            .exists(assign =>
              lineOf(assign) > firstLine && lineOf(assign) < line && roots.contains(assign.getTarget.toString)
            )
        }
      }
      .getOrElse(true)

  private def argumentRootName(expression: Expression): Maybe[String] =
    unwrapExpression(expression) match
      case nameExpr: NameExpr               => Present(nameExpr.getNameAsString)
      case fieldAccessExpr: FieldAccessExpr => Present(fieldAccessExpr.getScope.toString)
      case _                                => Absent

  private def nullableConditionalBranches(conditionalExpr: ConditionalExpr): Maybe[(Expression, Expression)] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Maybe.when(isNullLiteral(conditionalExpr.getThenExpr) && !isNullLiteral(conditionalExpr.getElseExpr)) {
          checkedExpression -> conditionalExpr.getElseExpr
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Maybe.when(isNullLiteral(conditionalExpr.getElseExpr) && !isNullLiteral(conditionalExpr.getThenExpr)) {
              checkedExpression -> conditionalExpr.getThenExpr
            }
          )
      )

  private def collectionNullEmptyBranches(binaryExpr: BinaryExpr): Maybe[(Expression, String)] =
    Maybe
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
            Absent
      }
      .flatten

  private def emptyReceiver(expression: Expression, negated: Boolean): Maybe[Expression] =
    val candidateExpression =
      if negated then
        unwrapExpression(expression) match
          case unaryExpr: UnaryExpr if unaryExpr.getOperator == UnaryExpr.Operator.LOGICAL_COMPLEMENT =>
            Present(unaryExpr.getExpression)
          case _ =>
            Absent
      else Present(expression)

    candidateExpression.flatMap { candidate =>
      unwrapExpression(candidate) match
        case methodCallExpr: MethodCallExpr
            if methodCallExpr.getNameAsString == "isEmpty" &&
              methodCallExpr.getArguments.isEmpty &&
              methodCallExpr.getScope.isPresent =>
          Present(methodCallExpr.getScope.get)
        case _ =>
          Absent
    }
  end emptyReceiver

  private def isStandaloneLogicalExpression(expression: Expression): Boolean =
    expression.getParentNode.toMaybe match
      case Present(_: EnclosedExpr) =>
        expression.getParentNode.toMaybe.flatMap(_.getParentNode.toMaybe) match
          case Present(parentBinaryExpr: BinaryExpr)
              if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
            false
          case _ =>
            true
      case Present(parentBinaryExpr: BinaryExpr)
          if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(parentBinaryExpr.getOperator) =>
        false
      case _ =>
        true

  private def isNameCallOnExpression(expression: Expression, checkedExpression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "name" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toMaybe.exists(scope => sameExpression(scope, checkedExpression))
      case _ =>
        false

  private def enumValueOfCall(expression: Expression, checkedExpression: Expression): Maybe[String] =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "valueOf" &&
            methodCallExpr.getArguments.size() == 1 &&
            methodCallExpr.getScope.isPresent &&
            isNameCallOnExpression(methodCallExpr.getArgument(0), checkedExpression) =>
        Present(methodCallExpr.getScope.get.toString)
      case _ =>
        Absent

  private def singleLambdaParameterName(lambdaExpr: LambdaExpr): Maybe[String] =
    Maybe.when(lambdaExpr.getParameters.size() == 1)(lambdaExpr.getParameter(0).getNameAsString)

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

  private def optionalChainSource(methodCallExpr: MethodCallExpr): Maybe[Expression] =
    val chain           = methodCallScopeChain(methodCallExpr)
    val ofNullableCalls = chain.filter(_.getNameAsString == "ofNullable")
    Maybe.when(ofNullableCalls.size == 1 && ofNullableCalls.head.getArguments.size() == 1)(
      ofNullableCalls.head.getArgument(0)
    )

  private def exactOptionalChain(methodCallExpr: MethodCallExpr, expectedMethodNames: Set[String]): Boolean =
    methodCallScopeChain(methodCallExpr).map(_.getNameAsString).toSet == expectedMethodNames

  private def optionalSingleMapArgument(methodCallExpr: MethodCallExpr): Maybe[Expression] =
    val chain    = methodCallScopeChain(methodCallExpr)
    val mapCalls = chain.filter(_.getNameAsString == "map")
    Maybe.when(mapCalls.size == 1 && mapCalls.head.getArguments.size() == 1)(mapCalls.head.getArgument(0))

  private def nullUtilsOptionalMatch(methodCallExpr: MethodCallExpr): Maybe[NullLiftMatch] =
    Maybe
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

  private def enumConverterOptionalMatch(methodCallExpr: MethodCallExpr): Maybe[EnumConverterMatch] =
    Maybe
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
            case lambdaExpr: LambdaExpr => Present(lambdaExpr)
            case _                      => Absent
          parameterName   <- singleLambdaParameterName(lambdaExpr)
          lambdaBody      <- lambdaBodyExpression(lambdaExpr)
          targetEnumOwner <- enumValueOfCall(lambdaBody, new NameExpr(parameterName))
        yield EnumConverterMatch(orElseCall, sourceExpression, targetEnumOwner)
      }

  private def safeListOptionalMatch(methodCallExpr: MethodCallExpr): Maybe[SafeListMatch] =
    Maybe
      .when(
        methodCallExpr.getNameAsString == "orElse" &&
          methodCallExpr.getArguments.size() == 1 &&
          isListOfCall(methodCallExpr.getArgument(0)) &&
          exactOptionalChain(methodCallExpr, Set("orElse", "ofNullable"))
      )(methodCallExpr)
      .flatMap { orElseCall =>
        optionalChainSource(orElseCall).map(sourceExpression => SafeListMatch(orElseCall, sourceExpression))
      }

  private def enumConverterConditionalMatch(conditionalExpr: ConditionalExpr): Maybe[EnumConverterMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nullBranch, nonNullBranch) =>
      enumValueOfCallInExpression(nonNullBranch, checkedExpression).map(targetEnumOwner =>
        EnumConverterMatch(
          conditionalExpr,
          checkedExpression,
          targetEnumOwner,
          Maybe.when(!isNullLiteral(nullBranch))(nullBranch)
        )
      )
    }

  private def enumValueOfCallInExpression(expression: Expression, checkedExpression: Expression): Maybe[String] =
    Maybe.fromOption(
      unwrapExpression(expression)
        .findAll(classOf[MethodCallExpr])
        .asScala
        .toSeq
        .flatMap(methodCallExpr => enumValueOfCall(methodCallExpr, checkedExpression))
        .headOption
    )

  private def enumValueOfCallInStatement(statement: Statement, checkedExpression: Expression): Maybe[String] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumValueOfCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toMaybe.flatMap(enumValueOfCallInExpression(_, checkedExpression))
      case _ =>
        Absent

  private def enumConverterValueOfNullableSource(methodCallExpr: MethodCallExpr): Maybe[(Expression, String)] =
    Maybe.when(
      methodCallExpr.getNameAsString == "valueOfNullable" &&
        methodCallExpr.getArguments.size() >= 2 &&
        methodCallExpr.getScope.toMaybe.exists(scope =>
          scope.toString == "EnumConverter" || scope.toString.endsWith(".EnumConverter")
        )
    ) {
      methodCallExpr.getArgument(0) -> methodCallExpr.getArgument(1).toString.stripSuffix(".class")
    }

  private def enumConverterValueOfNullableCallInExpression(
      expression: Expression,
      checkedExpression: Expression
  ): Maybe[(MethodCallExpr, String)] =
    Maybe.fromOption(
      unwrapExpression(expression)
        .findAll(classOf[MethodCallExpr])
        .asScala
        .toSeq
        .flatMap { methodCallExpr =>
          enumConverterValueOfNullableSource(methodCallExpr).flatMap { case (sourceExpression, targetEnumOwner) =>
            Maybe.when(sameExpression(sourceExpression, checkedExpression))(methodCallExpr -> targetEnumOwner)
          }
        }
        .headOption
    )

  private def enumConverterValueOfNullableCallInStatement(
      statement: Statement,
      checkedExpression: Expression
  ): Maybe[(MethodCallExpr, String)] =
    statement match
      case expressionStmt: ExpressionStmt =>
        enumConverterValueOfNullableCallInExpression(expressionStmt.getExpression, checkedExpression)
      case returnStmt: ReturnStmt =>
        returnStmt.getExpression.toMaybe.flatMap(enumConverterValueOfNullableCallInExpression(_, checkedExpression))
      case _ =>
        Absent

  private def singleThenStatement(ifStmt: IfStmt): Maybe[Statement] =
    ifStmt.getThenStmt match
      case blockStmt: BlockStmt =>
        Maybe.when(blockStmt.getStatements.size() == 1)(blockStmt.getStatement(0))
      case statement =>
        Present(statement)

  private def redundantEnumConverterNullGuardMatch(ifStmt: IfStmt): Maybe[RedundantEnumConverterNullGuardMatch] =
    Maybe.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement         <- singleThenStatement(guardedIfStmt)
        _                 <- enumConverterValueOfNullableCallInStatement(statement, checkedExpression)
      yield RedundantEnumConverterNullGuardMatch(guardedIfStmt, checkedExpression)
    }

  private def redundantEnumConverterNullGuardMatch(
      conditionalExpr: ConditionalExpr
  ): Maybe[RedundantEnumConverterNullGuardMatch] =
    nullGuardedConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, _, nonNullBranch) =>
      enumConverterValueOfNullableCallInExpression(nonNullBranch, checkedExpression).map(_ =>
        RedundantEnumConverterNullGuardMatch(conditionalExpr, checkedExpression)
      )
    }

  private def enumConverterIfGuardMatch(ifStmt: IfStmt): Maybe[EnumConverterMatch] =
    Maybe.when(ifStmt.getElseStmt.isEmpty)(ifStmt).flatMap { guardedIfStmt =>
      for
        checkedExpression <- nullComparedExpression(guardedIfStmt.getCondition, BinaryExpr.Operator.NOT_EQUALS)
        statement         <- singleThenStatement(guardedIfStmt)
        targetEnumOwner   <- enumValueOfCallInStatement(statement, checkedExpression)
      yield EnumConverterMatch(guardedIfStmt, checkedExpression, targetEnumOwner)
    }

  private def notNullEnumConverterNullableMatch(
      methodCallExpr: MethodCallExpr,
      memo: JavaLintSemanticMemo
  ): Maybe[NotNullEnumConverterNullableMatch] =
    for
      (sourceExpression, targetEnumOwner) <- enumConverterValueOfNullableSource(methodCallExpr)
      proven                              <- provenNonNullOf(memo, sourceExpression)
    yield NotNullEnumConverterNullableMatch(methodCallExpr, sourceExpression, targetEnumOwner, proven.originLabels)

  private def provenNonNullOf(
      memo: JavaLintSemanticMemo,
      expression: Expression
  ): Maybe[NullProvenance.ProvenNonNull] =
    memo.provenanceOf(expression) match
      case proven: NullProvenance.ProvenNonNull => Present(proven)
      case NullProvenance.NotProven             => Absent

  private def resolvedEnumDeclaration(expression: Expression): Maybe[(String, Set[String])] =
    for
      resolvedType <- Result.catching[Throwable](expression.calculateResolvedType()).toMaybe
      if resolvedType.isReferenceType
      declaration <- resolvedType.asReferenceType().getTypeDeclaration.toMaybe
      if declaration.isEnum
    yield (declaration.getQualifiedName, declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet)

  private def isOptionalType(typeText: String): Boolean =
    rawTypeText(typeText) == "Optional"

  private def hasSuppressionEscape(node: com.github.javaparser.ast.Node): Boolean =
    def carriesSuppression(annotations: Seq[com.github.javaparser.ast.expr.AnnotationExpr]): Boolean =
      annotations.exists(annotation =>
        Set("SuppressWarnings", "SuppressFBWarnings").contains(annotation.getNameAsString)
      )
    val ownAnnotations = node match
      case fieldDeclaration: FieldDeclaration =>
        fieldDeclaration.getAnnotations.asScala.toSeq
      case parameter: Parameter => parameter.getAnnotations.asScala.toSeq
      case classDeclaration: ClassOrInterfaceDeclaration =>
        classDeclaration.getAnnotations.asScala.toSeq
      case enumDeclaration: EnumDeclaration => enumDeclaration.getAnnotations.asScala.toSeq
      case methodDeclaration: MethodDeclaration =>
        methodDeclaration.getAnnotations.asScala.toSeq
      case _ => Nil
    carriesSuppression(ownAnnotations) ||
    node
      .findAncestor(classOf[MethodDeclaration])
      .toMaybe
      .exists(method => carriesSuppression(method.getAnnotations.asScala.toSeq)) ||
    node.findAncestor(classOf[TypeDeclaration[?]]).toMaybe.exists {
      case classDeclaration: ClassOrInterfaceDeclaration =>
        carriesSuppression(classDeclaration.getAnnotations.asScala.toSeq)
      case enumDeclaration: EnumDeclaration =>
        carriesSuppression(enumDeclaration.getAnnotations.asScala.toSeq)
      case _ => false
    }
  end hasSuppressionEscape

  private def coveredSwitchLabels(entries: Seq[SwitchEntry]): Set[String] =
    entries.flatMap { entry =>
      Maybe.when(!entry.isDefault && entry.getGuard.isEmpty)(entry).toChunk.flatMap { unguardedEntry =>
        unguardedEntry.getLabels.asScala.toSeq.flatMap(switchLabelName)
      }
    }.toSet

  private def switchLabelName(label: Expression): Maybe[String] =
    unwrapExpression(label) match
      case nameExpr: NameExpr           => Present(nameExpr.getNameAsString)
      case fieldAccess: FieldAccessExpr => Present(fieldAccess.getNameAsString)
      case recordPattern: RecordPatternExpr =>
        Present(rawTypeText(recordPattern.getType.asString))
      case typePattern: TypePatternExpr => Present(rawTypeText(typePattern.getType.asString))
      case pattern: PatternExpr =>
        Maybe.fromOption(pattern.toString.split('(').headOption.map(rawTypeText).filter(_.nonEmpty))
      case _ => Absent

  private def closedSwitchConstants(
      selector: Expression,
      fileIndex: JavaLintFileIndex
  ): Maybe[Set[String]] =
    resolvedEnumDeclaration(selector).map(_._2).orElse(syntacticClosedConstants(selector, fileIndex))

  private def syntacticClosedConstants(
      selector: Expression,
      fileIndex: JavaLintFileIndex
  ): Maybe[Set[String]] =
    val enclosingEnum = selector.findAncestor(classOf[EnumDeclaration]).toMaybe.filter { _ =>
      unwrapExpression(selector) match
        case _: ThisExpr => true
        case fieldAccess: FieldAccessExpr =>
          Maybe(fieldAccess.getScope).exists(_.isInstanceOf[ThisExpr])
        case _ => false
    }
    enclosingEnum
      .map(_.getEntries.asScala.toSeq.map(_.getNameAsString).toSet)
      .orElse {
        syntacticSelectorTypeSimpleName(selector, fileIndex).flatMap { typeSimpleName =>
          enumConstantsBySimpleName(fileIndex, typeSimpleName).orElse {
            sealedPermittedNames(fileIndex, typeSimpleName)
          }
        }
      }
  end syntacticClosedConstants

  private def enumConstantsBySimpleName(
      fileIndex: JavaLintFileIndex,
      simpleName: String
  ): Maybe[Set[String]] =
    Maybe.fromOption(
      fileIndex.compilationUnit
        .findAll(classOf[EnumDeclaration])
        .asScala
        .toSeq
        .find(_.getNameAsString == simpleName)
        .map(_.getEntries.asScala.toSeq.map(_.getNameAsString).toSet)
    )

  private def sealedPermittedNames(
      fileIndex: JavaLintFileIndex,
      simpleName: String
  ): Maybe[Set[String]] =
    Maybe
      .fromOption(
        fileIndex.compilationUnit
          .findAll(classOf[ClassOrInterfaceDeclaration])
          .asScala
          .toSeq
          .find(_.getNameAsString == simpleName)
      )
      .flatMap { declaration =>
        val permitted = declaration.getPermittedTypes.asScala.toSeq.map(t => rawTypeText(t.asString))
        Maybe.when(permitted.nonEmpty)(permitted.toSet)
      }

  private def syntacticSelectorTypeSimpleName(
      selector: Expression,
      fileIndex: JavaLintFileIndex
  ): Maybe[String] =
    unwrapExpression(selector) match
      case _: ThisExpr =>
        selector
          .findAncestor(classOf[ClassOrInterfaceDeclaration])
          .toMaybe
          .map(_.getNameAsString)
      case nameExpr: NameExpr =>
        declaredTypeSimpleNameOfVariable(selector, fileIndex, nameExpr.getNameAsString)
      case fieldAccess: FieldAccessExpr =>
        declaredTypeSimpleNameOfVariable(selector, fileIndex, fieldAccess.getNameAsString)
      case call: MethodCallExpr =>
        val enclosingClassNames = selector
          .findAncestor(classOf[ClassOrInterfaceDeclaration])
          .toMaybe
          .map(_.getNameAsString)
          .toChunk
        val candidates = fileIndex.compilationUnit
          .findAll(classOf[MethodDeclaration])
          .asScala
          .toSeq
          .filter(_.getNameAsString == call.getNameAsString)
        val preferred = enclosingClassNames.flatMap { ownerName =>
          candidates.find { candidate =>
            candidate
              .findAncestor(classOf[ClassOrInterfaceDeclaration])
              .toMaybe
              .exists(
                _.getNameAsString == ownerName
              )
          }
        }
        Maybe
          .fromOption(preferred.headOption.orElse(candidates.headOption))
          .map(candidate => rawTypeText(candidate.getType.asString))
      case _ => Absent

  private def declaredTypeSimpleNameOfVariable(
      selector: Expression,
      fileIndex: JavaLintFileIndex,
      variableName: String
  ): Maybe[String] =
    val enclosingMethodParameters = selector
      .findAncestor(classOf[MethodDeclaration])
      .toMaybe
      .toChunk
      .flatMap { method =>
        method.getParameters.asScala.toSeq.collectFirst {
          case parameter if parameter.getNameAsString == variableName =>
            rawTypeText(parameter.getType.asString)
        }
      }
    val enclosingFields = selector
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .toChunk
      .flatMap { owner =>
        owner.getFields.asScala.toSeq.flatMap { field =>
          Maybe.when(field.getVariables.asScala.toSeq.exists(_.getNameAsString == variableName)) {
            rawTypeText(field.getElementType.asString)
          }
        }
      }
    val anyField = fileIndex.compilationUnit
      .findAll(classOf[FieldDeclaration])
      .asScala
      .toSeq
      .collectFirst {
        case field if field.getVariables.asScala.toSeq.exists(_.getNameAsString == variableName) =>
          rawTypeText(field.getElementType.asString)
      }
    Maybe.fromOption(
      enclosingMethodParameters.headOption.orElse(enclosingFields.headOption).orElse(anyField)
    )
  end declaredTypeSimpleNameOfVariable

  private def sourceEnumConstants(
      sourceExpression: Expression,
      fileIndex: JavaLintFileIndex
  ): Maybe[(String, Set[String])] =
    resolvedEnumDeclaration(sourceExpression)
      .map { case (qualifiedName, constants) =>
        (qualifiedName.split('.').last, constants)
      }
      .orElse {
        syntacticSelectorTypeSimpleName(sourceExpression, fileIndex).flatMap { typeSimpleName =>
          enumConstantsBySimpleName(fileIndex, typeSimpleName).map(constants => (typeSimpleName, constants))
        }
      }
      .orElse {
        unwrapExpression(sourceExpression) match
          case fieldAccess: FieldAccessExpr =>
            Maybe.fromOption(
              fileIndex.compilationUnit
                .findAll(classOf[EnumDeclaration])
                .asScala
                .toSeq
                .find(_.getEntries.asScala.toSeq.exists(_.getNameAsString == fieldAccess.getNameAsString))
                .map(enumDeclaration =>
                  (
                    enumDeclaration.getNameAsString,
                    enumDeclaration.getEntries.asScala.toSeq.map(_.getNameAsString).toSet
                  )
                )
            )
          case _ => Absent
      }

  private def valueOfTargetEnumConstants(
      call: MethodCallExpr,
      fileIndex: JavaLintFileIndex
  ): Maybe[(String, Set[String])] =
    val resolved = for
      resolvedMethod <- Result.catching[Throwable](call.resolve()).toMaybe
      declaringType  <- Maybe(resolvedMethod.declaringType())
      if declaringType.isEnum
    yield (
      declaringType.getQualifiedName.split('.').last,
      declaringType.asEnum().getEnumConstants.asScala.toSeq.map(_.getName).toSet
    )
    resolved.orElse {
      call.getScope.toMaybe.flatMap { scope =>
        val targetSimpleName = rawTypeText(scope.toString)
        enumConstantsBySimpleName(fileIndex, targetSimpleName).map(constants => (targetSimpleName, constants))
      }
    }

  private final case class EnumConstantAccess(
      constantName: String,
      typeName: String,
      typeConstants: Set[String]
  )

  private def enumConstantAccess(expression: Expression): Maybe[EnumConstantAccess] =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        for
          resolvedConstant <- Result.catching[Throwable](fieldAccessExpr.resolve()).toMaybe.collect {
            case enumConstant: ResolvedEnumConstantDeclaration => enumConstant
          }
          resolvedType <- Result.catching[Throwable](fieldAccessExpr.calculateResolvedType()).toMaybe
          if resolvedType.isReferenceType
          declaration <- resolvedType.asReferenceType().getTypeDeclaration.toMaybe
          if declaration.isEnum
        yield EnumConstantAccess(
          constantName = resolvedConstant.getName,
          typeName = declaration.getQualifiedName,
          typeConstants = declaration.asEnum().getEnumConstants.asScala.map(_.getName).toSet
        )
      case _ => Absent

  private def identitySwitchArm(entry: SwitchEntry): Maybe[(String, Expression)] =
    val labels = entry.getLabels.asScala.toSeq
    for
      _         <- Maybe.when(!entry.isDefault)(())
      _         <- Maybe.when(entry.getGuard.isEmpty)(())
      label     <- Maybe.when(labels.sizeIs == 1)(labels.head)
      labelName <- Maybe(label).collect { case nameExpr: NameExpr => nameExpr.getNameAsString }
      statements = entry.getStatements.asScala.toSeq
      expression <- Maybe
        .when(statements.sizeIs == 1) {
          statements.head match
            case expressionStmt: ExpressionStmt => Present(expressionStmt.getExpression)
            case returnStmt: ReturnStmt         => returnStmt.getExpression.toMaybe
            case _                              => Absent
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
  ): Maybe[SameNameEnumSwitchMatch] =
    val armOptions = entries.map(identitySwitchArm)
    for
      (sourceTypeName, sourceConstants) <- resolvedEnumDeclaration(selector)
      arms <- Maybe.when(armOptions.nonEmpty && armOptions.forall(_.isDefined))(armOptions.flatten)
      _    <- Maybe.when(arms.map(_._1).toSet == sourceConstants && arms.size == sourceConstants.size)(())
      targets = arms.flatMap((_, expression) => enumConstantAccess(expression))
      _ <- Maybe.when(targets.sizeIs == arms.size)(())
      targetTypes = targets.map(_.typeName).distinct
      targetType <- Maybe.when(targetTypes.sizeIs == 1)(targetTypes.head)
      // every arm maps case X -> Target.X with identical constant names
      _ <- Maybe
        .when(arms.zip(targets).forall { case ((labelName, _), target) => labelName == target.constantName })(())
      targetConstants = targets.head.typeConstants
      // mandatory constant-set equality: genuine translation vocabularies are never flagged
      _ <- Maybe.when(sourceConstants == targetConstants)(())
    yield SameNameEnumSwitchMatch(lineNode, selector, sourceTypeName, targetType)
  end sameNameEnumSwitchMatch

  private def nullSensitiveBinaryExpression(binaryExpr: BinaryExpr): Maybe[Expression] =
    Maybe
      .when(Set(BinaryExpr.Operator.EQUALS, BinaryExpr.Operator.NOT_EQUALS).contains(binaryExpr.getOperator)) {
        if isNullLiteral(binaryExpr.getLeft) then Present(binaryExpr.getRight)
        else if isNullLiteral(binaryExpr.getRight) then Present(binaryExpr.getLeft)
        else Absent
      }
      .flatten

  private def nullSensitiveCallArgument(methodCallExpr: MethodCallExpr): Maybe[Expression] =
    val scopeText     = methodCallExpr.getScope.toMaybe.map(_.toString).getOrElse("")
    val argumentCount = methodCallExpr.getArguments.size()
    val name          = methodCallExpr.getNameAsString
    val nullSensitive =
      (name == "ofNullable" && scopeText == "Optional" && argumentCount == 1) ||
        (Set("isNull", "nonNull").contains(name) && scopeText == "Objects" && argumentCount == 1) ||
        (name == "requireNonNullElse" && scopeText == "Objects" && argumentCount == 2)
    Maybe.when(nullSensitive)(methodCallExpr.getArgument(0))

  // if-throw null checks are owned by no-annotation-owned-validation; lambda slices are owned by its validation-lambda scan
  private def ownedByAnnotationOwnedValidation(node: Node): Boolean =
    insideThrowingIfCondition(node) || insideValidationLambda(node)

  private def insideThrowingIfCondition(node: Node): Boolean =
    node.getParentNode.toMaybe match
      case Present(ifStmt: IfStmt) =>
        containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toMaybe.exists(containsThrowStatement)
      case Present(parentExpression: Expression) => insideThrowingIfCondition(parentExpression)
      case _                                     => false

  private def insideValidationLambda(node: Node): Boolean =
    node.findAncestor(classOf[LambdaExpr]).toMaybe.exists { lambdaExpr =>
      lambdaOwningMethodName(lambdaExpr).exists(validationLambdaMethodNames.contains)
    }

  private def nullLiftConditionalMatch(conditionalExpr: ConditionalExpr): Maybe[NullLiftMatch] =
    nullableConditionalBranches(conditionalExpr).flatMap { case (checkedExpression, nonNullBranch) =>
      Maybe.when(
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

  private def safeListConditionalMatch(conditionalExpr: ConditionalExpr): Maybe[SafeListMatch] =
    nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.EQUALS)
      .flatMap(checkedExpression =>
        Maybe.when(
          isListOfCall(conditionalExpr.getThenExpr) && sameExpression(conditionalExpr.getElseExpr, checkedExpression)
        ) {
          SafeListMatch(conditionalExpr, checkedExpression)
        }
      )
      .orElse(
        nullComparedExpression(conditionalExpr.getCondition, BinaryExpr.Operator.NOT_EQUALS)
          .flatMap(checkedExpression =>
            Maybe.when(
              isListOfCall(conditionalExpr.getElseExpr) && sameExpression(
                conditionalExpr.getThenExpr,
                checkedExpression
              )
            ) {
              SafeListMatch(conditionalExpr, checkedExpression)
            }
          )
      )

  private def resolvedExpressionTypeDescription(expression: Expression): Maybe[String] =
    Result
      .catching[Throwable](expression.calculateResolvedType())
      .toMaybe
      .map(resolvedType => Result.catching[Throwable](resolvedType.describe()).toMaybe.getOrElse(resolvedType.toString))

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
      Maybe
        .when(rawTypeText(fieldDeclaration.getElementType.asString) == "Cache") {
          fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString)
        }
        .getOrElse(Nil)
    }.toSet

  private def isCacheGetCall(methodCallExpr: MethodCallExpr, fileIndex: JavaLintFileIndex): Boolean =
    methodCallExpr.getNameAsString == "get" &&
      methodCallExpr.getArguments.size() == 2 &&
      (
        methodCallExpr.getScope.toMaybe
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
          .exists(returnStmt => returnStmt.getExpression.toMaybe.exists(expressionReturnsNull))
      case _ =>
        false

  private def enumConverterFinding(context: JavaLintContext, matchResult: EnumConverterMatch): LintFinding =
    val replacement = matchResult.defaultExpression match
      case Present(defaultExpression) =>
        s"EnumConverter.valueOfNullable(${matchResult.sourceExpression}, ${matchResult.targetEnumOwner}.class, $defaultExpression)"
      case Absent =>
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

  private def injectedFieldNullGuardFinding(
      context: JavaLintContext,
      matchResult: InjectedFieldNullGuardMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-injected-field-null-guard",
      message =
        s"injected field '${matchResult.fieldName}' is non-null by contract; remove the null guard on '${matchResult.checkedExpression}' (annotate the field @Nullable if absence is intentional)"
    )

  private def noRedundantBlankHelperFinding(
      context: JavaLintContext,
      matchResult: RedundantBlankHelperMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-redundant-blank-helper",
      message =
        s"private helper '${matchResult.methodName}' only duplicates core-ng Strings.isBlank; inline Strings.isBlank(${matchResult.parameterName}) at its call sites and delete the helper"
    )

  private def catchReturnNullFinding(context: JavaLintContext, matchResult: CatchReturnNullMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "catch-return-null",
      message =
        s"'${matchResult.methodName}' returns null from a catch of ${matchResult.caughtTypeName}; return Optional, a Result value, or rethrow instead of flattening the failure into an absent value",
      severity = Severity.Warning
    )

  private def exceptionBranchReturnFinding(
      context: JavaLintContext,
      matchResult: ExceptionBranchReturnMatch
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "exception-branch-return",
      message =
        s"catch of ${matchResult.caughtTypeName} in '${matchResult.methodName}' returns a fixed value (${matchResult.returnedExpression}); let the specific exception propagate, translate it at the boundary, or handle the failure explicitly",
      severity = Severity.Warning
    )

  private def repeatedDecodeFinding(context: JavaLintContext, matchResult: RepeatedDecodeMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "repeated-decode-in-method",
      message =
        s"'${matchResult.decodeCallText}' is decoded again although the same call already ran on line ${matchResult.firstDecodeLine}; decode once into a local and reuse it",
      severity = Severity.Warning
    )

  private def sameNameEnumConversionFinding(
      context: JavaLintContext,
      matchResult: SameNameEnumSwitchMatch,
      semanticMemoOpt: Maybe[JavaLintSemanticMemo]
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
  private val ownedValidationAnnotations = Set(
    "core.framework.api.validate.Digits",
    "core.framework.api.validate.Max",
    "core.framework.api.validate.Min",
    "core.framework.api.validate.NotBlank",
    "core.framework.api.validate.NotNull",
    "core.framework.api.validate.Pattern",
    "core.framework.api.validate.Size"
  )

  val noValidationOnMongoIdApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoValidationOnMongoId: RuleScan = (context, fileIndex, _) =>
    val resolution = annotationNameResolution(fileIndex.compilationUnit)
    fileIndex.fieldDeclarations.flatMap { field =>
      val resolvedNames   = resolution.resolveAll(field.getAnnotations.asScala.toSeq)
      val validationNames = resolvedNames.filter(ownedValidationAnnotations.contains)
      Maybe
        .when(resolvedNames.contains("core.framework.mongo.Id") && validationNames.nonEmpty)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(field),
            rule = "no-validation-on-mongo-id",
            message =
              s"Mongo @Id field '${field.getVariable(0).getNameAsString}' must not carry validation annotation(s) ${validationNames.map(_.split('.').last).toSeq.sorted.mkString(", ")}; the id is assigned by the store, not validated"
          )
        )
        .toChunk
    }

end NullabilityRules
