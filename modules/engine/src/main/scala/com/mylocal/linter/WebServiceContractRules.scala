package com.mylocal.linter
import com.github.javaparser.ast.`type`.Type
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, FieldDeclaration, MethodDeclaration, Parameter}
import com.github.javaparser.ast.expr.{
  AnnotationExpr,
  BinaryExpr,
  ConditionalExpr,
  Expression,
  FieldAccessExpr,
  LambdaExpr,
  LiteralExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr,
  NullLiteralExpr,
  UnaryExpr
}
import com.github.javaparser.ast.stmt.IfStmt
import com.mylocal.tooling.LintFinding
import kyo.{Maybe, Result}

import scala.jdk.CollectionConverters.*

val webserviceHttpMethodAnnotations = Set("GET", "POST", "PUT", "DELETE", "PATCH")

object WebServiceContractRules:
  val scanWebserviceExactlyOneHttpMethod: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.collect {
      case methodDeclaration
          if isWebServiceMethod(methodDeclaration) &&
            httpMethodAnnotations(methodDeclaration).size != 1 =>
        val annotations = httpMethodAnnotations(methodDeclaration)
        val summary     = if annotations.isEmpty then "none" else annotations.mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodDeclaration),
          rule = "webservice-exactly-one-http-method",
          message =
            s"WebService method '${methodDeclaration.getNameAsString}' has HTTP annotations [$summary]; declare exactly one of @GET/@POST/@PUT/@DELETE/@PATCH"
        )
    }

  val webserviceExactlyOneHttpMethodApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanWebserviceVerbHttpMethodMatch: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { methodDeclaration =>
      val httpMethods = httpMethodAnnotations(methodDeclaration)
      Maybe
        .when(isWebServiceMethod(methodDeclaration) && httpMethods.sizeIs == 1) {
          val verb = camelWords(methodDeclaration.getNameAsString).headOption.map(_.toLowerCase).getOrElse("")
          val expectedMethods: Set[String] = verb match
            case "create" => Set("POST")
            case "get" | "list" | "search" =>
              if hasBodyBeanParameter(methodDeclaration) then Set.empty else Set("GET")
            case "update" => Set("PUT", "PATCH")
            case "upsert" => Set("PUT")
            case "delete" => Set("DELETE")
            case _        => Set.empty
          Maybe.when(expectedMethods.nonEmpty && !expectedMethods.contains(httpMethods.head)) {
            LintFinding(
              file = context.displayPath,
              line = lineOf(methodDeclaration),
              rule = "webservice-verb-http-method-match",
              message =
                s"WebService method '${methodDeclaration.getNameAsString}' verb '$verb' requires HTTP ${expectedMethods.toSeq.sorted.mkString("or ")} but is annotated @${httpMethods.head}; align the verb and HTTP annotation"
            )
          }
        }
        .flatten
        .toChunk
    }

  val webserviceVerbHttpMethodMatchApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanWebserviceImplNaming: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDeclaration =>
      val implementedTypes = classDeclaration.getImplementedTypes.asScala.toSeq
      Maybe
        .when(!classDeclaration.isInterface && !classDeclaration.isAbstract && implementedTypes.sizeIs == 1) {
          val implementedName = rawTypeText(implementedTypes.head.asString)
          Maybe.when(
            implementedName.endsWith("WebService") && classDeclaration.getNameAsString != s"${implementedName}Impl"
          ) {
            LintFinding(
              file = context.displayPath,
              line = lineOf(classDeclaration),
              rule = "webservice-impl-naming",
              message =
                s"class '${classDeclaration.getNameAsString}' implements '$implementedName'; implementation classes are named '${implementedName}Impl' exactly"
            )
          }
        }
        .flatten
        .toChunk
    }

  val webserviceImplNamingApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanWebserviceMethodRequiresPath: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.collect {
      case methodDeclaration
          if isWebServiceMethod(methodDeclaration) &&
            !hasPathAnnotation(methodDeclaration) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodDeclaration),
          rule = "webservice-method-requires-path",
          message = s"WebService method '${methodDeclaration.getNameAsString}' is missing method-level @Path"
        )
    }

  val webserviceMethodRequiresPathApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanWebservicePathParamMatch: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap {
      case methodDeclaration if isWebServiceMethod(methodDeclaration) =>
        val pathValueOpt =
          Maybe.fromOption(methodDeclaration.getAnnotations.asScala.toSeq.flatMap(pathAnnotationValue).headOption)
        pathValueOpt.toChunk.flatMap { pathValue =>
          val expectedNames = pathVariables(pathValue)
          val actualNames   = methodDeclaration.getParameters.asScala.toSeq.flatMap(pathParamName).toSet
          val missingNames  = expectedNames.diff(actualNames)
          val extraNames    = actualNames.diff(expectedNames)

          Maybe.when(missingNames.nonEmpty || extraNames.nonEmpty) {
            val missingText =
              Maybe.when(missingNames.nonEmpty)(s"missing @PathParam for ${missingNames.toSeq.sorted.mkString(", ")}")
            val extraText =
              Maybe.when(extraNames.nonEmpty)(s"extra @PathParam ${extraNames.toSeq.sorted.mkString(", ")}")
            LintFinding(
              file = context.displayPath,
              line = lineOf(methodDeclaration),
              rule = "webservice-path-param-match",
              message =
                s"WebService method '${methodDeclaration.getNameAsString}' path '$pathValue' has mismatched params: ${(missingText.toChunk ++ extraText.toChunk).mkString("; ")}"
            )
          }
        }
      case _ =>
        Nil
    }

  val webservicePathParamMatchApplicable: JavaLintContext => Boolean = context => isApiContractPath(context.displayPath)

  val scanWebserviceSingleRequestBean: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.collect {
      case methodDeclaration
          if isWebServiceMethod(methodDeclaration) &&
            requestBeanParameters(methodDeclaration).size > 1 =>
        val parameterNames = requestBeanParameters(methodDeclaration).map(_.getNameAsString).mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodDeclaration),
          rule = "webservice-single-request-bean",
          message =
            s"WebService method '${methodDeclaration.getNameAsString}' has multiple request bean parameters: $parameterNames"
        )
    }

  val webserviceSingleRequestBeanApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanWebserviceQueryParamBeanShape: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap {
      case methodDeclaration
          if isWebServiceMethod(methodDeclaration) &&
            httpMethodAnnotations(methodDeclaration).exists(Set("GET", "DELETE").contains) =>
        requestBeanParameters(methodDeclaration).flatMap { parameter =>
          resolvedClassDeclaration(parameter, fileIndex).toChunk.flatMap { requestClass =>
            nonStaticFields(requestClass).flatMap { fieldDeclaration =>
              val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
              val missingQueryParamFinding = Maybe.when(!hasAnnotation(fieldDeclaration, "QueryParam")) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(fieldDeclaration),
                  rule = "webservice-query-param-bean-shape",
                  message =
                    s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' must use @QueryParam"
                )
              }
              val propertyFinding = Maybe.when(hasAnnotation(fieldDeclaration, "Property")) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(fieldDeclaration),
                  rule = "webservice-query-param-bean-shape",
                  message =
                    s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' uses @Property; query-param beans use @QueryParam"
                )
              }
              val complexTypeFinding = Maybe.when(isComplexQueryParamType(fieldDeclaration.getElementType)) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(fieldDeclaration),
                  rule = "webservice-query-param-bean-shape",
                  message =
                    s"GET/DELETE request bean '${requestClass.getNameAsString}' field '$fieldNames' has complex type '${fieldDeclaration.getElementType}'; query-param beans must stay flat value fields"
                )
              }

              Seq(missingQueryParamFinding, propertyFinding, complexTypeFinding).flatten
            }
          }
        }
      case _ =>
        Nil
    }

  val webserviceQueryParamBeanShapeApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanNoMethodLevelRequestDefault: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap { methodDeclaration =>
        val requestParamNames = methodDeclaration.getParameters.asScala.toSeq
          .filter(p => isRequestParameterType(p.getTypeAsString))
          .map(_.getNameAsString)
          .toSet

        if requestParamNames.isEmpty then Nil
        else
          methodBody(methodDeclaration).toChunk.flatMap { body =>
            val nullUtilsFindings = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
              Maybe.when(isNullUtilsDefaultCoalescingCall(call, requestParamNames)) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(call),
                  rule = "no-method-level-request-default",
                  message =
                    "request field default belongs on the DTO declaration (@NotNull + initializer), not service-side coalescing"
                )
              }
            }

            val ternaryFindings = body.findAll(classOf[ConditionalExpr]).asScala.toSeq.flatMap { conditionalExpr =>
              Maybe.when(isTernaryRequestDefaultCoalescing(conditionalExpr, requestParamNames)) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(conditionalExpr),
                  rule = "no-method-level-request-default",
                  message =
                    "request field default belongs on the DTO declaration (@NotNull + initializer), not service-side coalescing"
                )
              }
            }

            nullUtilsFindings ++ ternaryFindings
          }
        end if
      }
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val noMethodLevelRequestDefaultApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoPathParamBlankGuard: RuleScan = (context, fileIndex, _) =>
    val isLayerScoped = isApiServiceOrWebPackage(fileIndex.packageName, context.displayPath)

    fileIndex.methodDeclarations
      .flatMap { methodDeclaration =>
        val pathParamNames = methodDeclaration.getParameters.asScala.toSeq.collect {
          case p if isPathParam(p) =>
            p.getNameAsString
          case p if isLayerScoped && rawTypeName(p.getTypeAsString) == "String" && p.getAnnotations.isEmpty =>
            p.getNameAsString
        }.toSet

        if pathParamNames.isEmpty then Nil
        else
          methodBody(methodDeclaration).toChunk.flatMap { body =>
            body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
              val hasThrow =
                containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toMaybe.exists(containsThrowStatement)
              Maybe.when(
                hasThrow && pathParamNames.exists(name => isDirectParamBlankOrNullGuard(ifStmt.getCondition, name))
              ) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(ifStmt),
                  rule = "no-path-param-blank-guard",
                  message =
                    "path parameters are route-bound and never null/blank; this guard is dead code (move the invariant to the route/caller)"
                )
              }
            }
          }
      }
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val noPathParamBlankGuardApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  private def enclosingWebServiceInterface(methodDeclaration: MethodDeclaration): Maybe[ClassOrInterfaceDeclaration] =
    methodDeclaration
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .filter(owner => owner.isInterface && owner.getNameAsString.endsWith("WebService"))

  private def isWebServiceMethod(methodDeclaration: MethodDeclaration): Boolean =
    enclosingWebServiceInterface(methodDeclaration).nonEmpty

  private def httpMethodAnnotations(methodDeclaration: MethodDeclaration): Seq[String] =
    methodDeclaration.getAnnotations.asScala.toSeq
      .map(_.getNameAsString)
      .filter(webserviceHttpMethodAnnotations.contains)

  private def hasPathAnnotation(methodDeclaration: MethodDeclaration): Boolean =
    methodDeclaration.getAnnotations.asScala.exists(_.getNameAsString == "Path")

  private def pathVariables(pathValue: String): Set[String] =
    """:([A-Za-z_][A-Za-z0-9_]*)""".r.findAllMatchIn(pathValue).map(_.group(1)).toSet

  private def pathParamName(parameter: Parameter): Maybe[String] =
    annotationStringValue(parameter, "PathParam")

  private def isPathParam(parameter: Parameter): Boolean =
    hasAnnotation(parameter, "PathParam")

  private def isQueryParam(parameter: Parameter): Boolean =
    hasAnnotation(parameter, "QueryParam")

  private def requestBeanParameters(methodDeclaration: MethodDeclaration): Seq[Parameter] =
    methodDeclaration.getParameters.asScala.toSeq.filterNot(parameter =>
      isPathParam(parameter) || isQueryParam(parameter)
    )

  private def hasBodyBeanParameter(methodDeclaration: MethodDeclaration): Boolean =
    requestBeanParameters(methodDeclaration).exists(parameter => isRequestParameterType(parameter.getTypeAsString))

  private def classDeclarationBySimpleName(
      fileIndex: JavaLintFileIndex,
      simpleName: String
  ): Maybe[ClassOrInterfaceDeclaration] =
    Maybe.fromOption(
      fileIndex.compilationUnit
        .findAll(classOf[ClassOrInterfaceDeclaration])
        .asScala
        .toSeq
        .find(_.getNameAsString == simpleName)
    )

  private def resolvedClassDeclaration(
      parameter: Parameter,
      fileIndex: JavaLintFileIndex
  ): Maybe[ClassOrInterfaceDeclaration] =
    classDeclarationBySimpleName(fileIndex, parameter.getType.asString).orElse {
      Result
        .catching[Throwable](parameter.getType.resolve())
        .toMaybe
        .filter(_.isReferenceType)
        .flatMap(_.asReferenceType().getTypeDeclaration.toMaybe)
        .flatMap(_.toAst(classOf[ClassOrInterfaceDeclaration]).toMaybe)
    }

  private def nonStaticFields(classDeclaration: ClassOrInterfaceDeclaration): Seq[FieldDeclaration] =
    classDeclaration.getFields.asScala.toSeq.filterNot(_.isStatic)

  private def isComplexQueryParamType(fieldType: Type): Boolean =
    val rawType = rawTypeText(fieldType.asString)

    fieldType.isArrayType ||
    Set("List", "Set", "Collection", "Map", "Optional").contains(rawType) ||
    requestResponseContractSuffixes.exists(rawType.endsWith)

  private def isRequestParameterType(typeName: String): Boolean =
    val raw = rawTypeName(typeName)
    raw.endsWith("Request") || raw.endsWith("AJAXRequest")

  private def isRequestFieldAccess(expression: Expression, requestParamNames: Set[String]): Boolean =
    unwrapExpression(expression) match
      case fieldAccessExpr: FieldAccessExpr =>
        unwrapExpression(fieldAccessExpr.getScope) match
          case nameExpr: NameExpr => requestParamNames.contains(nameExpr.getNameAsString)
          case _                  => false
      case _ => false

  private def isNullUtilsDefaultCoalescingCall(call: MethodCallExpr, requestParamNames: Set[String]): Boolean =
    val isNullUtils = (call.getNameAsString == "orElse" || call.getNameAsString == "orElseGet") &&
      call.getScope.toMaybe.exists(s => s.toString == "NullUtils" || s.toString.endsWith(".NullUtils"))

    isNullUtils && {
      if call.getArguments.size() >= 2 && isRequestFieldAccess(call.getArgument(0), requestParamNames) then true
      else if call.getArguments.size() >= 3 then
        val firstArgIsRequest = unwrapExpression(call.getArgument(0)) match
          case nameExpr: NameExpr => requestParamNames.contains(nameExpr.getNameAsString)
          case _                  => false
        firstArgIsRequest && isLambdaOrMethodRefFieldAccessor(call.getArgument(1))
      else false
    }

  private def isLambdaOrMethodRefFieldAccessor(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr if lambdaExpr.getParameters.size() == 1 =>
        val paramName = lambdaExpr.getParameter(0).getNameAsString
        lambdaExpr.findAll(classOf[FieldAccessExpr]).asScala.exists { fa =>
          unwrapExpression(fa.getScope) match
            case nameExpr: NameExpr => nameExpr.getNameAsString == paramName
            case _                  => false
        }
      case _: MethodReferenceExpr =>
        true
      case _ =>
        false

  private def isLiteralOrConstantFallback(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case _: NullLiteralExpr => false
      case _: LiteralExpr     => true
      case unaryExpr: UnaryExpr =>
        unwrapExpression(unaryExpr.getExpression).isInstanceOf[LiteralExpr]
      case fieldAccessExpr: FieldAccessExpr =>
        val name = fieldAccessExpr.getNameAsString
        fieldAccessExpr.toString == "Boolean.FALSE" ||
        fieldAccessExpr.toString == "Boolean.TRUE" ||
        isAllCapsConstant(name)
      case nameExpr: NameExpr =>
        isAllCapsConstant(nameExpr.getNameAsString)
      case methodCallExpr: MethodCallExpr =>
        isListOfCall(methodCallExpr) ||
        methodCallExpr.getNameAsString == "emptyList" ||
        methodCallExpr.getNameAsString == "emptySet" ||
        methodCallExpr.getNameAsString == "emptyMap"
      case _ =>
        false

  private def isTernaryRequestDefaultCoalescing(
      conditionalExpr: ConditionalExpr,
      requestParamNames: Set[String]
  ): Boolean =
    nullGuardedConditionalBranches(conditionalExpr).exists { case (checkedExpression, nullBranch, nonNullBranch) =>
      isRequestFieldAccess(checkedExpression, requestParamNames) &&
      sameExpression(nonNullBranch, checkedExpression) &&
      isLiteralOrConstantFallback(nullBranch)
    }

  private def isApiServiceOrWebPackage(packageName: String, displayPath: String): Boolean =
    packageName.endsWith(".api") || packageName.endsWith(".service") || packageName.endsWith(".web") ||
      packageName.contains(".api.") || packageName.contains(".service.") || packageName.contains(".web.") ||
      displayPath.replace('\\', '/').contains("/api/") ||
      displayPath.replace('\\', '/').contains("/service/") ||
      displayPath.replace('\\', '/').contains("/web/")

  private def isDirectParamBlankOrNullGuard(condition: Expression, paramName: String): Boolean =
    unwrapExpression(condition) match
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.OR =>
        isDirectParamBlankOrNullGuard(binaryExpr.getLeft, paramName) ||
        isDirectParamBlankOrNullGuard(binaryExpr.getRight, paramName)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.AND =>
        isDirectParamBlankOrNullGuard(binaryExpr.getLeft, paramName) ||
        isDirectParamBlankOrNullGuard(binaryExpr.getRight, paramName)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.EQUALS =>
        nullComparedExpression(binaryExpr, BinaryExpr.Operator.EQUALS).exists(isExactParamNameExpr(_, paramName))
      case methodCallExpr: MethodCallExpr if isBlankCheckCall(methodCallExpr) =>
        blankCheckExpression(methodCallExpr).exists(isExactParamNameExpr(_, paramName))
      case methodCallExpr: MethodCallExpr if isStringEmptyCheckCall(methodCallExpr) =>
        emptyCheckExpression(methodCallExpr).exists(isExactParamNameExpr(_, paramName))
      case _ =>
        false

  private def isStringEmptyCheckCall(methodCallExpr: MethodCallExpr): Boolean =
    (methodCallExpr.getNameAsString == "isEmpty" &&
      methodCallExpr.getScope.toMaybe.exists(_.toString == "Strings")) ||
      (methodCallExpr.getNameAsString == "isEmpty" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.isPresent)

  private def isExactParamNameExpr(expression: Expression, paramName: String): Boolean =
    unwrapExpression(expression) match
      case nameExpr: NameExpr => nameExpr.getNameAsString == paramName
      case _                  => false
end WebServiceContractRules
