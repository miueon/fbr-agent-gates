package com.mylocal.linter
import com.github.javaparser.ast.`type`.Type
import com.github.javaparser.ast.body.{
  ConstructorDeclaration,
  EnumConstantDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  Parameter,
  TypeDeclaration,
  VariableDeclarator
}
import com.github.javaparser.ast.expr.{
  AnnotationExpr,
  AssignExpr,
  BinaryExpr,
  Expression,
  FieldAccessExpr,
  IntegerLiteralExpr,
  LambdaExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  NameExpr,
  NormalAnnotationExpr,
  NullLiteralExpr,
  ObjectCreationExpr,
  ThisExpr,
  UnaryExpr
}
import com.github.javaparser.ast.stmt.{BlockStmt, ExpressionStmt, IfStmt, ReturnStmt}
import com.github.javaparser.ast.{CompilationUnit, Node}
import com.github.javaparser.resolution.declarations.{ResolvedFieldDeclaration, ResolvedValueDeclaration}
import com.github.javaparser.symbolsolver.javaparsermodel.declarations.JavaParserFieldDeclaration
import com.mylocal.tooling.LintFinding
import kyo.{Absent, Maybe, Present, Result}

import scala.jdk.CollectionConverters.*

enum AnnotationOwnedValidationKind:
  case NullCheck, BlankCheck, EmptyCheck

final case class AnnotatedFieldContract(
    topLevelOwnerQualifiedName: String,
    ownerQualifiedName: String,
    fieldName: String,
    annotationNames: Set[String],
    sizeMin: Maybe[Int],
    topLevelAnnotationNames: Set[String],
    ownerDisplayName: String
):
  def hasNotNull: Boolean  = annotationNames.contains("NotNull")
  def hasNotBlank: Boolean = annotationNames.contains("NotBlank")
  def hasMinSize: Boolean  = sizeMin.exists(_ >= 1)
  def isRequestOwned: Boolean =
    val simpleName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    simpleName.endsWith("Request") || simpleName.endsWith("AJAXRequest")

  def isDtoOwned: Boolean =
    val simpleName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    dtoContractSuffixes.exists(simpleName.endsWith)

  def isDomainEntityOwned: Boolean =
    topLevelAnnotationNames.contains("Table") || topLevelAnnotationNames.contains("Collection")

  def isLiteralAssignmentOwned: Boolean =
    isDtoOwned || isDomainEntityOwned

  def supports(kind: AnnotationOwnedValidationKind): Boolean =
    kind match
      case AnnotationOwnedValidationKind.NullCheck  => hasNotNull
      case AnnotationOwnedValidationKind.BlankCheck => hasNotNull && hasNotBlank
      case AnnotationOwnedValidationKind.EmptyCheck => hasMinSize

  // trusted executable annotation contract source: deserialized DTO/API/message beans whose @NotNull is enforced by framework deserialization
  def isTrustedContractSource: Boolean = isDtoOwned

  def originLabel: String = s"$ownerDisplayName.$fieldName"

  def ownerSummary: String =
    val simpleOwnerName = topLevelOwnerQualifiedName.split('.').lastOption.getOrElse(topLevelOwnerQualifiedName)
    s"$simpleOwnerName.$fieldName"
end AnnotatedFieldContract

object AnnotatedFieldContract:
  def resolve(expression: Expression): Maybe[AnnotatedFieldContract] =
    val resolvedFieldOpt =
      unwrapExpression(expression) match
        case fieldAccessExpr: FieldAccessExpr =>
          Result.catching[Throwable](fieldAccessExpr.resolve()).toMaybe
        case nameExpr: NameExpr =>
          Result.catching[Throwable](nameExpr.resolve()).toMaybe
        case _ =>
          Absent
    resolvedFieldOpt
      .collect { case resolvedField: ResolvedFieldDeclaration => resolvedField }
      .flatMap(fromResolvedField)

  def fromResolvedField(resolvedField: ResolvedFieldDeclaration): Maybe[AnnotatedFieldContract] =
    val ownerQualifiedNameOpt = Result.catching[Throwable](resolvedField.declaringType().getQualifiedName).toMaybe
    val packageName = Result.catching[Throwable](resolvedField.declaringType().getPackageName).toMaybe.getOrElse("")
    val fieldDeclarationOpt =
      resolvedField.toAst(classOf[FieldDeclaration]).toMaybe.orElse {
        Result.catching[Throwable](resolvedField.asInstanceOf[JavaParserFieldDeclaration].getWrappedNode).toMaybe
      }

    for
      ownerQualifiedName <- ownerQualifiedNameOpt
      fieldDeclaration   <- fieldDeclarationOpt
      topLevelOwnerQualifiedName = nestedOwnerQualifiedName(packageName, ownerQualifiedName).getOrElse(
        ownerQualifiedName
      )
      contract = AnnotatedFieldContract(
        topLevelOwnerQualifiedName = topLevelOwnerQualifiedName,
        ownerQualifiedName = ownerQualifiedName,
        fieldName = resolvedField.getName,
        annotationNames = fieldDeclaration.getAnnotations.asScala.map(_.getNameAsString).toSet,
        sizeMin = sizeMin(fieldDeclaration.getAnnotations.asScala.toSeq),
        topLevelAnnotationNames = topLevelAnnotationNames(fieldDeclaration),
        ownerDisplayName = Maybe
          .when(packageName.nonEmpty)(ownerQualifiedName.stripPrefix(s"$packageName."))
          .getOrElse(ownerQualifiedName)
      )
    yield contract
  end fromResolvedField

  private def topLevelAnnotationNames(fieldDeclaration: FieldDeclaration): Set[String] =
    outermostEnclosingClass(fieldDeclaration)
      .map(_.getAnnotations.asScala.map(_.getNameAsString).toSet)
      .getOrElse(Set.empty)

  private def sizeMin(annotations: Seq[AnnotationExpr]): Maybe[Int] =
    Maybe
      .fromOption(annotations.collectFirst {
        case annotationExpr: NormalAnnotationExpr if annotationExpr.getNameAsString == "Size" =>
          Maybe
            .fromOption(annotationExpr.getPairs.asScala.collectFirst {
              case pair if pair.getNameAsString == "min" =>
                parseIntLiteral(pair.getValue)
            })
            .flatten
      })
      .flatten

  private def parseIntLiteral(expression: Expression): Maybe[Int] =
    unwrapExpression(expression) match
      case integerLiteralExpr: IntegerLiteralExpr =>
        Result.catching[Throwable](integerLiteralExpr.asNumber().intValue()).toMaybe
      case _ =>
        Absent
end AnnotatedFieldContract

final case class AnnotationOwnedValidationMatch(
    lineNode: Node,
    ownerLabel: String,
    dedupKey: String,
    kinds: Set[AnnotationOwnedValidationKind]
)

enum AnnotationContractViolationKind:
  case NullAssignment, BlankLiteralAssignment, EmptyCollectionAssignment

final case class AnnotationContractViolatingAssignmentMatch(
    lineNode: Node,
    fieldContract: AnnotatedFieldContract,
    kind: AnnotationContractViolationKind
)

object AnnotationContractRules:
  val scanAnnotationOwnedValidation: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap { memo =>
      val directMatches = fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
            Maybe
              .when(
                containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toMaybe.exists(containsThrowStatement)
              ) {
                collectDirectValidationMatches(ifStmt.getCondition, memo)
              }
              .getOrElse(Nil)
          }
        }
      }
      val lambdaMatches =
        fileIndex.compilationUnit.findAll(classOf[LambdaExpr]).asScala.toSeq.flatMap(lambdaValidationMatches(_, memo))
      val optionalMatches = fileIndex.methodCalls.flatMap(optionalValidationMatch)

      mergeAnnotationOwnedValidationMatches(directMatches ++ lambdaMatches ++ optionalMatches)
        .map(annotationOwnedValidationFinding(context, _))
    }

  val scanAnnotationContractViolatingAssignment: RuleScan = (context, fileIndex, _) =>
    fileIndex.assignmentExpressions
      .flatMap(annotationContractViolatingAssignmentMatch)
      .map(annotationContractViolatingAssignmentFinding(context, _))

  val annotationContractViolatingAssignmentApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/")

  private def isSetOfCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "of" &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toMaybe.exists(_.toString == "Set")
      case _ =>
        false

  private def isCollectionsEmptyFactoryCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        Set("emptyList", "emptySet").contains(methodCallExpr.getNameAsString) &&
        methodCallExpr.getArguments.isEmpty &&
        methodCallExpr.getScope.toMaybe.exists(_.toString == "Collections")
      case _ =>
        false

  private def isEmptyCollectionFactoryCall(expression: Expression): Boolean =
    isListOfCall(expression) || isSetOfCall(expression) || isCollectionsEmptyFactoryCall(expression)

  private def isWhitespaceOnlyStringLiteral(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case literalStringValueExpr: LiteralStringValueExpr =>
        literalStringValueExpr.getValue.trim.isEmpty
      case _ =>
        false

  private def isInsideConstructor(assignExpr: AssignExpr): Boolean =
    assignExpr.findAncestor(classOf[ConstructorDeclaration]).isPresent

  private def collectDirectValidationMatches(
      expression: Expression,
      memo: JavaLintSemanticMemo
  ): Seq[AnnotationOwnedValidationMatch] =
    unwrapExpression(expression) match
      case binaryExpr: BinaryExpr
          if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(binaryExpr.getOperator) =>
        collectDirectValidationMatches(binaryExpr.getLeft, memo) ++ collectDirectValidationMatches(
          binaryExpr.getRight,
          memo
        )
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.EQUALS =>
        nullCheckCandidate(binaryExpr, memo).toChunk
      case methodCallExpr: MethodCallExpr =>
        directMethodValidationMatch(methodCallExpr).toChunk
      case _ =>
        Nil

  // deterministic null-check slice: consumes the trusted @NotNull provenance query, so direct fields,
  // supported aliases, and source-resolved helper parameters are all covered beyond only *Request owners
  private def nullCheckCandidate(
      binaryExpr: BinaryExpr,
      memo: JavaLintSemanticMemo
  ): Maybe[AnnotationOwnedValidationMatch] =
    val candidateExpressionOpt =
      if unwrapExpression(binaryExpr.getLeft).isInstanceOf[NullLiteralExpr] then Present(binaryExpr.getRight)
      else if unwrapExpression(binaryExpr.getRight).isInstanceOf[NullLiteralExpr] then Present(binaryExpr.getLeft)
      else Absent

    candidateExpressionOpt.flatMap { candidateExpression =>
      memo.provenanceOf(candidateExpression) match
        case proven: NullProvenance.ProvenNonNull =>
          Present(
            AnnotationOwnedValidationMatch(
              binaryExpr,
              proven.originLabels.mkString(", "),
              proven.originLabels.mkString("|"),
              Set(AnnotationOwnedValidationKind.NullCheck)
            )
          )
        case NullProvenance.NotProven =>
          Absent
    }
  end nullCheckCandidate

  private def directMethodValidationMatch(
      methodCallExpr: MethodCallExpr
  ): Maybe[AnnotationOwnedValidationMatch] =
    blankCheckExpression(methodCallExpr)
      .flatMap(expression =>
        AnnotatedFieldContract
          .resolve(expression)
          .filter(_.isRequestOwned)
          .filter(_.supports(AnnotationOwnedValidationKind.BlankCheck))
          .map(contract =>
            contractValidationMatch(methodCallExpr, contract, Set(AnnotationOwnedValidationKind.BlankCheck))
          )
      )
      .orElse(
        emptyCheckExpression(methodCallExpr)
          .flatMap(expression =>
            AnnotatedFieldContract
              .resolve(expression)
              .filter(_.isRequestOwned)
              .filter(_.supports(AnnotationOwnedValidationKind.EmptyCheck))
              .map(contract =>
                contractValidationMatch(methodCallExpr, contract, Set(AnnotationOwnedValidationKind.EmptyCheck))
              )
          )
      )

  private def contractValidationMatch(
      lineNode: Node,
      contract: AnnotatedFieldContract,
      kinds: Set[AnnotationOwnedValidationKind]
  ): AnnotationOwnedValidationMatch =
    AnnotationOwnedValidationMatch(
      lineNode = lineNode,
      ownerLabel = contract.ownerSummary,
      dedupKey = s"${contract.ownerQualifiedName}.${contract.fieldName}",
      kinds = kinds
    )

  private def optionalValidationMatch(methodCallExpr: MethodCallExpr): Maybe[AnnotationOwnedValidationMatch] =
    Maybe
      .when(methodCallExpr.getNameAsString == "orElseThrow") {
        val chain                  = methodCallScopeChain(methodCallExpr)
        val ofNullableCallOpt      = Maybe.fromOption(chain.find(_.getNameAsString == "ofNullable"))
        val fieldFromOfNullableOpt = ofNullableCallOpt.flatMap(ofNullableValidatedField)
        val mappedFieldOpt = Maybe.fromOption(chain.find(_.getNameAsString == "map")).flatMap(mappedOptionalField)
        val filterKinds    = chain.filter(_.getNameAsString == "filter").flatMap(optionalFilterKinds).toSet
        val nullCheckKinds = fieldFromOfNullableOpt.toChunk
          .filter(fieldFromOfNullable =>
            mappedFieldOpt.forall(mappedField =>
              mappedField.ownerQualifiedName == fieldFromOfNullable.ownerQualifiedName &&
                mappedField.fieldName == fieldFromOfNullable.fieldName
            )
          )
          .filter(_.supports(AnnotationOwnedValidationKind.NullCheck))
          .map(_ => AnnotationOwnedValidationKind.NullCheck)
          .toSet
        val valueFieldOpt = mappedFieldOpt.orElse(fieldFromOfNullableOpt)
        val redundantFilterKinds = valueFieldOpt.toChunk.flatMap { contract =>
          filterKinds.filter(contract.supports)
        }.toSet
        val allKinds = nullCheckKinds ++ redundantFilterKinds

        valueFieldOpt
          .filter(_ => allKinds.nonEmpty)
          .map(contract => contractValidationMatch(methodCallExpr, contract, allKinds))
      }
      .flatten

  private def ofNullableValidatedField(methodCallExpr: MethodCallExpr): Maybe[AnnotatedFieldContract] =
    Maybe
      .when(
        methodCallExpr.getNameAsString == "ofNullable" &&
          methodCallExpr.getArguments.size() == 1
      )(methodCallExpr.getArgument(0))
      .flatMap(AnnotatedFieldContract.resolve)
      .filter(_.isRequestOwned)

  private def mappedOptionalField(methodCallExpr: MethodCallExpr): Maybe[AnnotatedFieldContract] =
    Maybe
      .when(
        methodCallExpr.getNameAsString == "map" &&
          methodCallExpr.getArguments.size() == 1
      )(methodCallExpr.getArgument(0))
      .flatMap(mapLambdaFieldExpression)
      .flatMap(AnnotatedFieldContract.resolve)
      .filter(_.isRequestOwned)

  private def optionalFilterKinds(methodCallExpr: MethodCallExpr): Set[AnnotationOwnedValidationKind] =
    Maybe
      .when(
        methodCallExpr.getNameAsString == "filter" &&
          methodCallExpr.getArguments.size() == 1
      )(methodCallExpr.getArgument(0))
      .flatMap(mapLambdaFieldExpression)
      .map(filterValidationKinds)
      .getOrElse(Set.empty)

  private def filterValidationKinds(expression: Expression): Set[AnnotationOwnedValidationKind] =
    unwrapExpression(expression) match
      case unaryExpr: UnaryExpr if unaryExpr.getOperator == UnaryExpr.Operator.LOGICAL_COMPLEMENT =>
        filterValidationKinds(unaryExpr.getExpression)
      case methodCallExpr: MethodCallExpr =>
        Set(
          blankCheckExpression(methodCallExpr).map(_ => AnnotationOwnedValidationKind.BlankCheck),
          emptyCheckExpression(methodCallExpr).map(_ => AnnotationOwnedValidationKind.EmptyCheck)
        ).flatten
      case binaryExpr: BinaryExpr
          if Set(BinaryExpr.Operator.OR, BinaryExpr.Operator.AND).contains(binaryExpr.getOperator) =>
        filterValidationKinds(binaryExpr.getLeft) ++ filterValidationKinds(binaryExpr.getRight)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.NOT_EQUALS =>
        Maybe
          .when(
            unwrapExpression(binaryExpr.getLeft).isInstanceOf[NullLiteralExpr] ||
              unwrapExpression(binaryExpr.getRight).isInstanceOf[NullLiteralExpr]
          )(Set(AnnotationOwnedValidationKind.NullCheck))
          .getOrElse(Set.empty)
      case _ =>
        Set.empty

  private def lambdaValidationMatches(
      lambdaExpr: LambdaExpr,
      memo: JavaLintSemanticMemo
  ): Seq[AnnotationOwnedValidationMatch] =
    Maybe
      .when(lambdaOwningMethodName(lambdaExpr).exists(validationLambdaMethodNames.contains))(lambdaExpr)
      .toChunk
      .flatMap { lambda =>
        lambda.getBody match
          case expressionStmt: ExpressionStmt =>
            collectDirectValidationMatches(expressionStmt.getExpression, memo)
          case blockStmt: BlockStmt =>
            val returnMatches = blockStmt.findAll(classOf[ReturnStmt]).asScala.toSeq.flatMap { returnStmt =>
              returnStmt.getExpression.toMaybe.toChunk.flatMap(collectDirectValidationMatches(_, memo))
            }
            val guardMatches = blockStmt.findAll(classOf[IfStmt]).asScala.toSeq.flatMap { ifStmt =>
              Maybe
                .when(
                  containsThrowStatement(ifStmt.getThenStmt) || ifStmt.getElseStmt.toMaybe
                    .exists(containsThrowStatement)
                ) {
                  collectDirectValidationMatches(ifStmt.getCondition, memo)
                }
                .getOrElse(Nil)
            }
            returnMatches ++ guardMatches
          case _ =>
            Nil
      }

  private def mergeAnnotationOwnedValidationMatches(
      matches: Seq[AnnotationOwnedValidationMatch]
  ): Seq[AnnotationOwnedValidationMatch] =
    matches
      .groupBy(matchResult => (lineOf(matchResult.lineNode), matchResult.dedupKey))
      .toSeq
      .sortBy(_._1)
      .flatMap { case (_, groupedMatches) =>
        groupedMatches.headOption.map { firstMatch =>
          firstMatch.copy(kinds = groupedMatches.flatMap(_.kinds).toSet)
        }
      }

  private def annotationOwnedValidationFinding(
      context: JavaLintContext,
      matchResult: AnnotationOwnedValidationMatch
  ): LintFinding =
    val orderedKinds = Seq(
      AnnotationOwnedValidationKind.NullCheck,
      AnnotationOwnedValidationKind.BlankCheck,
      AnnotationOwnedValidationKind.EmptyCheck
    ).filter(matchResult.kinds.contains)
    val checkSummary = orderedKinds
      .map {
        case AnnotationOwnedValidationKind.NullCheck  => "null check"
        case AnnotationOwnedValidationKind.BlankCheck => "blank check"
        case AnnotationOwnedValidationKind.EmptyCheck => "empty check"
      }
      .mkString(" and ")
    val annotationSummary = orderedKinds
      .map {
        case AnnotationOwnedValidationKind.NullCheck  => "@NotNull"
        case AnnotationOwnedValidationKind.BlankCheck => "@NotNull @NotBlank"
        case AnnotationOwnedValidationKind.EmptyCheck => "@Size(min = 1)"
      }
      .distinct
      .mkString(" and ")

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-annotation-owned-validation",
      message =
        s"$checkSummary on contract field '${matchResult.ownerLabel}' is redundant; $annotationSummary already covers that contract"
    )
  end annotationOwnedValidationFinding

  private def annotationContractViolatingAssignmentMatch(
      assignExpr: AssignExpr
  ): Maybe[AnnotationContractViolatingAssignmentMatch] =
    Maybe
      .when(assignExpr.getOperator == AssignExpr.Operator.ASSIGN && !isInsideConstructor(assignExpr)) {
        for
          fieldContract <- AnnotatedFieldContract.resolve(assignExpr.getTarget)
          if fieldContract.isLiteralAssignmentOwned
          kind <- violatingAssignmentKind(fieldContract, assignExpr.getValue)
        yield AnnotationContractViolatingAssignmentMatch(assignExpr, fieldContract, kind)
      }
      .flatten

  private def violatingAssignmentKind(
      fieldContract: AnnotatedFieldContract,
      valueExpression: Expression
  ): Maybe[AnnotationContractViolationKind] =
    if fieldContract.hasNotNull && isNullLiteral(valueExpression) then
      Present(AnnotationContractViolationKind.NullAssignment)
    else if fieldContract.hasNotNull && fieldContract.hasNotBlank && isWhitespaceOnlyStringLiteral(valueExpression) then
      Present(AnnotationContractViolationKind.BlankLiteralAssignment)
    else if fieldContract.hasMinSize && isEmptyCollectionFactoryCall(valueExpression) then
      Present(AnnotationContractViolationKind.EmptyCollectionAssignment)
    else Absent

  private def annotationContractViolatingAssignmentFinding(
      context: JavaLintContext,
      matchResult: AnnotationContractViolatingAssignmentMatch
  ): LintFinding =
    val (assignmentSummary, annotationSummary) = matchResult.kind match
      case AnnotationContractViolationKind.NullAssignment =>
        "assignment of null" -> "@NotNull"
      case AnnotationContractViolationKind.BlankLiteralAssignment =>
        "blank string literal assignment" -> "@NotNull @NotBlank"
      case AnnotationContractViolationKind.EmptyCollectionAssignment =>
        "empty collection factory assignment" -> "@Size(min = 1)"

    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "no-annotation-contract-violating-assignment",
      message =
        s"$assignmentSummary to annotated field '${matchResult.fieldContract.ownerSummary}' violates its $annotationSummary contract"
    )
  val noJacksonAnnotationsApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoJacksonAnnotations: RuleScan = (context, fileIndex, _) =>
    val resolution       = annotationNameResolution(fileIndex.compilationUnit)
    val constructsMapper = compilationUnitConstructsJacksonMapper(fileIndex.compilationUnit)
    fileIndex.compilationUnit.findAll(classOf[AnnotationExpr]).asScala.toSeq.flatMap { annotation =>
      val resolvedName = resolution.resolve(annotation.getNameAsString)
      Maybe
        .when(
          resolvedName.exists(_.startsWith("com.fasterxml.jackson.annotation.")) &&
            !(constructsMapper && isMapperConfigurationAnnotation(annotation))
        )(
          LintFinding(
            file = context.displayPath,
            line = lineOf(annotation),
            rule = "no-jackson-annotations",
            message =
              s"Jackson annotation '${resolvedName.getOrElse(annotation.getNameAsString)}' must not be used in business code; use the core.framework.json machinery and keep Jackson annotations inside a class that constructs a Jackson mapper"
          )
        )
        .toChunk
    }

  private val jacksonMapperTypeNames = Set("ObjectMapper", "JsonMapper", "JSONMapper")

  private def simpleNameOf(text: String): String =
    text.takeWhile(_ != '<').split('.').lastOption.getOrElse(text).takeWhile(_ != '[').trim

  private def simpleTypeName(nodeType: Type): String = simpleNameOf(nodeType.asString)

  private def compilationUnitConstructsJacksonMapper(compilationUnit: CompilationUnit): Boolean =
    val factoryMethodNames = compilationUnit
      .findAll(classOf[MethodDeclaration])
      .asScala
      .toSeq
      .filter(method => jacksonMapperTypeNames.contains(simpleTypeName(method.getType)))
      .map(_.getNameAsString)
      .toSet
    val constructsViaNewOrBuilder =
      compilationUnit
        .findAll(classOf[ObjectCreationExpr])
        .asScala
        .exists(creation => jacksonMapperTypeNames.contains(simpleTypeName(creation.getType))) ||
        compilationUnit.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
          call.getNameAsString == "builder" &&
          call.getScope.toMaybe.exists(scope => jacksonMapperTypeNames.contains(simpleNameOf(scope.toString())))
        }
    val constructsViaFactoryCall = factoryMethodNames.nonEmpty &&
      compilationUnit.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
        factoryMethodNames.contains(call.getNameAsString) &&
        call.getScope.toMaybe.forall(_.isInstanceOf[ThisExpr])
      }
    constructsViaNewOrBuilder || constructsViaFactoryCall
  end compilationUnitConstructsJacksonMapper

  private def isMapperConfigurationAnnotation(annotation: AnnotationExpr): Boolean =
    var current: Maybe[Node] = maybeFromOptional(annotation.getParentNode)
    var result               = false
    var searching            = true
    while searching do
      current match
        case Present(_: TypeDeclaration[?]) =>
          result = true
          searching = false
        case Present(field: FieldDeclaration) =>
          result = jacksonMapperTypeNames.contains(simpleTypeName(field.getElementType))
          searching = false
        case Present(variable: VariableDeclarator) =>
          result = jacksonMapperTypeNames.contains(simpleTypeName(variable.getType))
          searching = false
        case Present(method: MethodDeclaration) =>
          result = jacksonMapperTypeNames.contains(simpleTypeName(method.getType))
          searching = false
        case Present(parameter: Parameter) =>
          result = jacksonMapperTypeNames.contains(simpleTypeName(parameter.getType))
          searching = false
        case Present(_: EnumConstantDeclaration) =>
          searching = false
        case Present(otherNode) =>
          current = maybeFromOptional(otherNode.getParentNode)
        case Absent =>
          searching = false
    end while
    result
  end isMapperConfigurationAnnotation

end AnnotationContractRules
