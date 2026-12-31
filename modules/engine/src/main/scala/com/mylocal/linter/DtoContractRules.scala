package com.mylocal.linter
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.`type`.Type
import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  EnumConstantDeclaration,
  EnumDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  RecordDeclaration,
  TypeDeclaration
}
import com.github.javaparser.ast.expr.AnnotationExpr
import com.mylocal.tooling.LintFinding
import kyo.{Absent, Maybe, Present}

import scala.jdk.CollectionConverters.*

final case class BoundaryDtoTypeMatch(
    lineNode: Node,
    dtoTypeName: String,
    boundaryLabel: String,
    expectation: String
)

final case class SerializedContractName(
    lineNode: Node,
    ownerName: String,
    javaName: String,
    serializedName: String,
    annotationName: String,
    ownerIdentity: String = ""
)

val irregularPluralNames = Set("people", "children", "men", "women", "teeth", "feet", "data", "media", "criteria")

val singularSWordAllowlist = Set("business", "status", "bonus", "glass", "class", "address")

val listContractDtoSuffixes = Seq("AJAXRequest", "AJAXResponse", "Request", "Response", "View")

val dtoContractSuffixes = listContractDtoSuffixes ++ Seq("Message")

val requestResponseContractSuffixes = Seq("AJAXRequest", "AJAXResponse", "Request", "Response")

object DtoContractRules:
  val scanDtoApiFieldNoRawArray: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.flatMap {
      case fieldDeclaration
          if fieldDeclaration.getVariables.asScala.exists(_.getType.isArrayType) &&
            enclosingDtoContractClass(fieldDeclaration).nonEmpty =>
        fieldDeclaration.getVariables.asScala.toSeq.filter(_.getType.isArrayType).map { variable =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-api-field-no-raw-array",
            message =
              s"DTO/API field '${variable.getNameAsString}' uses raw array type '${variable.getType}'; use List<T> or Set<T> for boundary contracts"
          )
        }
      case _ =>
        Nil
    }

  val dtoApiFieldNoRawArrayApplicable: JavaLintContext => Boolean = context => isApiContractPath(context.displayPath)

  val scanNoDtoRecordContract: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[RecordDeclaration]).asScala.toSeq.collect {
      case recordDeclaration if isDtoContractName(recordDeclaration.getNameAsString) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(recordDeclaration),
          rule = "no-dto-record-contract",
          message =
            s"DTO/API contract '${recordDeclaration.getNameAsString}' is a record; use a POJO with public fields"
        )
    }

  val noDtoRecordContractApplicable: JavaLintContext => Boolean = context => isApiContractPath(context.displayPath)

  val scanDtoRequestResponsePublicFieldsOnly: RuleScan = (context, fileIndex, _) =>
    val fieldFindings = fileIndex.fieldDeclarations.collect {
      case fieldDeclaration
          if !fieldDeclaration.isStatic &&
            !fieldDeclaration.isPublic &&
            enclosingDtoContractClass(fieldDeclaration).nonEmpty =>
        val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(fieldDeclaration),
          rule = "dto-request-response-public-fields-only",
          message = s"DTO/API contract field '$fieldNames' is not public; request/response/view DTOs use public fields"
        )
    }

    val accessorFindings = fileIndex.methodDeclarations.collect {
      case methodDeclaration
          if enclosingDtoContractClass(methodDeclaration).nonEmpty &&
            (
              (methodDeclaration.getNameAsString.startsWith("get") && methodDeclaration.getParameters.isEmpty) ||
                (methodDeclaration.getNameAsString.startsWith("is") && methodDeclaration.getParameters.isEmpty) ||
                (methodDeclaration.getNameAsString.startsWith("set") && methodDeclaration.getParameters.size() == 1)
            ) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodDeclaration),
          rule = "dto-request-response-public-fields-only",
          message =
            s"DTO/API contract method '${methodDeclaration.getNameAsString}' looks like an accessor; use direct public field access"
        )
    }

    fieldFindings ++ accessorFindings

  val dtoRequestResponsePublicFieldsOnlyApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanDtoNoInlineDefaultForOptionalObject: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.collect {
      case fieldDeclaration
          if !fieldDeclaration.isStatic &&
            !isNotNullAnnotated(fieldDeclaration) &&
            isNonContainerObjectType(fieldDeclaration.getElementType) &&
            enclosingDtoContractClass(fieldDeclaration).nonEmpty &&
            fieldDeclaration.getVariables.asScala.exists(_.getInitializer.isPresent) =>
        val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(fieldDeclaration),
          rule = "dto-no-inline-default-for-optional-object",
          message =
            s"optional DTO/API object field '$fieldNames' has an inline default; leave it null unless @NotNull requires a real value"
        )
    }

  val dtoNoInlineDefaultForOptionalObjectApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanBoBoundaryDtoSeparation: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations
      .flatMap(boundaryDtoTypeMatches)
      .map(boundaryDtoTypeFinding(context, _))

  val boBoundaryDtoSeparationApplicable: JavaLintContext => Boolean = context => isApiContractPath(context.displayPath)

  val scanDtoNestedTypeMustBeStatic: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDeclaration =>
      val immediateOwner = classDeclaration.findAncestor(classOf[TypeDeclaration[?]]).toMaybe
      Maybe
        .when(
          !classDeclaration.isInterface &&
            !classDeclaration.isStatic &&
            immediateOwner.exists {
              case owner: ClassOrInterfaceDeclaration => !owner.isInterface
              case _                                  => false
            } &&
            outermostEnclosingClass(classDeclaration).exists(owner => isDtoContractName(owner.getNameAsString))
        ) {
          LintFinding(
            file = context.displayPath,
            line = lineOf(classDeclaration),
            rule = "dto-nested-type-must-be-static",
            message =
              s"nested DTO type '${classDeclaration.getNameAsString}' must be declared 'public static class'; a non-static nested type captures the outer DTO instance"
          )
        }
        .toChunk
    }

  val dtoNestedTypeMustBeStaticApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanNoEnumDualContractAnnotations: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq.flatMap { enumDeclaration =>
      val annotationNames = enumDeclaration.getEntries.asScala.toSeq.flatMap { entry =>
        entry.getAnnotations.asScala.toSeq.map(_.getNameAsString)
      }
      val hasPersisted = annotationNames.exists(persistedEnumAnnotationNames.contains)
      val hasWire      = annotationNames.contains("Property")
      Maybe
        .when(hasPersisted && hasWire) {
          LintFinding(
            file = context.displayPath,
            line = lineOf(enumDeclaration),
            rule = "no-enum-dual-contract-annotations",
            message =
              s"enum '${enumDeclaration.getNameAsString}' carries both persisted (@DBEnumValue/@MongoEnumValue) and wire (@Property) annotations; one enum class carries one contract — split into distinct persisted and wire enums"
          )
        }
        .toChunk
    }

  val noEnumDualContractAnnotationsApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanDtoBooleanWrapperRequired: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.flatMap { fieldDeclaration =>
      Maybe
        .when(
          !fieldDeclaration.isStatic &&
            fieldDeclaration.getElementType.isPrimitiveType &&
            fieldDeclaration.getElementType.asString == "boolean" &&
            enclosingDtoContractClass(fieldDeclaration).nonEmpty
        ) {
          val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(fieldDeclaration),
            rule = "dto-boolean-wrapper-required",
            message =
              s"contract DTO field '$fieldNames' uses primitive 'boolean'; contract DTO fields use the 'Boolean' wrapper (default 'Boolean.FALSE' when a default is intended)"
          )
        }
        .toChunk
    }

  val dtoBooleanWrapperRequiredApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanDtoFieldRequiresPropertyOrQueryParam: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.collect {
      case fieldDeclaration
          if fieldDeclaration.isPublic &&
            !fieldDeclaration.isStatic &&
            enclosingDtoContractClass(fieldDeclaration).nonEmpty &&
            !hasSerializedContractAnnotation(fieldDeclaration) =>
        val fieldNames = fieldDeclaration.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(fieldDeclaration),
          rule = "dto-field-requires-property-or-queryparam",
          message = s"DTO/API contract field '$fieldNames' is missing @Property or @QueryParam"
        )
    }

  val dtoFieldRequiresPropertyOrQueryParamApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanDtoEnumValueRequiresProperty: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit
      .findAll(classOf[EnumDeclaration])
      .asScala
      .toSeq
      .filter(enumDeclaration =>
        enumDeclaration.getNameAsString.endsWith("View") ||
          enumDeclaration.getEntries.asScala.exists(hasAnnotation(_, "Property"))
      )
      .flatMap { enumDeclaration =>
        enumDeclaration.getEntries.asScala.toSeq.collect {
          case enumConstant if !hasAnnotation(enumConstant, "Property") =>
            LintFinding(
              file = context.displayPath,
              line = lineOf(enumConstant),
              rule = "dto-enum-value-requires-property",
              message =
                s"API enum '${enumDeclaration.getNameAsString}.${enumConstant.getNameAsString}' is missing @Property(name = \"...\")"
            )
        }
      }

  val dtoEnumValueRequiresPropertyApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanDtoNoDuplicatePropertyName: RuleScan = (context, fileIndex, _) =>
    def ownerIdentityOf(decl: com.github.javaparser.ast.body.TypeDeclaration[?]): String =
      val qualified = decl.getFullyQualifiedName.orElse(decl.getNameAsString)
      val beginLine = decl.getBegin.toMaybe.map(_.line).getOrElse(0)
      val endLine   = decl.getEnd.toMaybe.map(_.line).getOrElse(beginLine)
      qualified + "@" + beginLine + ":" + endLine
    val fieldNames = fileIndex.compilationUnit
      .findAll(classOf[ClassOrInterfaceDeclaration])
      .asScala
      .toSeq
      .filter(isDtoContractClassOrNestedBean)
      .flatMap(owner =>
        owner.getFields.asScala.toSeq
          .flatMap(serializedNamesFromField(_, owner.getNameAsString, ownerIdentityOf(owner)))
      )

    val enumNames = fileIndex.compilationUnit
      .findAll(classOf[EnumDeclaration])
      .asScala
      .toSeq
      .flatMap(enumDeclaration =>
        enumDeclaration.getEntries.asScala.toSeq
          .flatMap(
            serializedNamesFromEnumConstant(_, enumDeclaration.getNameAsString, ownerIdentityOf(enumDeclaration))
          )
      )

    (fieldNames ++ enumNames)
      .groupBy(name => (name.ownerIdentity, name.annotationName, name.serializedName))
      .values
      .flatMap { duplicates =>
        Maybe.when(duplicates.size > 1) {
          val first     = duplicates.minBy(lineOfName => lineOf(lineOfName.lineNode))
          val javaNames = duplicates.map(_.javaName).sorted.mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(first.lineNode),
            rule = "dto-no-duplicate-property-name",
            message =
              s"${first.ownerName} has duplicate @${first.annotationName} name '${first.serializedName}' on: $javaNames"
          )
        }
      }
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val dtoNoDuplicatePropertyNameApplicable: JavaLintContext => Boolean = context =>
    isApiContractPath(context.displayPath)

  val scanDtoPluralListOperationDrift: RuleScan = (context, fileIndex, _) =>
    val ruleId = "no-dto-plural-list-operation-drift"
    val exceptions = Maybe
      .fromOption(context.bindings.get(ruleId))
      .flatMap(_.pluralExceptions)
      .getOrElse(NamingPlacementRules.defaultPluralExceptions)
    val isApiPath = isApiContractPath(context.displayPath)
    val methodFindings = subcheckSeverityOf(context, ruleId, "method", ConfiguredSeverity.Warning).toChunk.flatMap {
      severity =>
        fileIndex.methodDeclarations.flatMap { methodDeclaration =>
          val ownerName = methodDeclaration
            .findAncestor(classOf[ClassOrInterfaceDeclaration])
            .toMaybe
            .map(_.getNameAsString)
            .getOrElse("")
          val ownerApplies =
            ownerName.endsWith("Service") || ownerName.endsWith("WebServiceImpl") || ownerName.endsWith("WebService")
          Maybe
            .when(isApiPath || ownerApplies) {
              singlePluralListMethodResource(methodDeclaration.getNameAsString, exceptions)
            }
            .flatten
            .map { resource =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(methodDeclaration),
                rule = ruleId,
                message =
                  s"method '${methodDeclaration.getNameAsString}' pluralizes list resource '$resource'; prefer list + singular noun",
                severity = severity
              )
            }
            .toChunk
        }
    }

    val classFindings = subcheckSeverityOf(context, ruleId, "dto", ConfiguredSeverity.Warning).toChunk.flatMap {
      severity =>
        fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap {
          classDeclaration =>
            singlePluralListDtoResource(classDeclaration.getNameAsString, exceptions).map { resource =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(classDeclaration),
                rule = ruleId,
                message =
                  s"class '${classDeclaration.getNameAsString}' pluralizes list resource '$resource'; prefer List + singular resource noun",
                severity = severity
              )
            }
        }
    }

    val pathFindings = subcheckSeverityOf(context, ruleId, "path", ConfiguredSeverity.Warning).toChunk.flatMap {
      severity =>
        fileIndex.compilationUnit.findAll(classOf[AnnotationExpr]).asScala.toSeq.flatMap { annotationExpr =>
          pathAnnotationValue(annotationExpr).toChunk.flatMap { pathValue =>
            pluralPathResources(pathValue, exceptions).map { resource =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(annotationExpr),
                rule = ruleId,
                message =
                  s"path '$pathValue' pluralizes resource '$resource'; keep the resource path noun singular — the list operation already carries the collection semantics",
                severity = severity
              )
            }
          }
        }
    }

    methodFindings ++ classFindings ++ pathFindings

  val dtoPluralListOperationDriftApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath) || isApiContractPath(context.displayPath)

  val scanDtoForbidCrossDtoNestedType: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap { semanticMemo =>
      fileIndex.fieldDeclarations.flatMap { field =>
        for
          currentTopLevelClass     <- outermostEnclosingClass(field).toChunk
          nestedOwnerQualifiedName <- semanticMemo.crossDtoNestedOwnerQualifiedName(field).toChunk
          currentTopLevelQualifiedName = qualifiedClassName(fileIndex.packageName, currentTopLevelClass.getNameAsString)
          if nestedOwnerQualifiedName != currentTopLevelQualifiedName
        yield
          val fieldNames = field.getVariables.asScala.toSeq.map(_.getNameAsString).mkString(", ")
          LintFinding(
            file = context.displayPath,
            line = lineOf(field),
            rule = "dto-forbid-cross-dto-nested-type",
            message =
              s"field '$fieldNames' uses nested type '${field.getElementType}' from '$nestedOwnerQualifiedName'; use a nested type on '${currentTopLevelClass.getNameAsString}' or promote the shared shape to a top-level *View"
          )
      }
    }

  val dtoForbidCrossDtoNestedTypeApplicable: JavaLintContext => Boolean = context =>
    isInterfaceDtoPath(context.displayPath)

  private def isInterfaceDtoPath(displayPath: String): Boolean =
    isApiContractPath(displayPath)

  private def isDtoContractName(name: String): Boolean =
    dtoContractSuffixes.exists(name.endsWith)

  private def isRequestResponseContractName(name: String): Boolean =
    requestResponseContractSuffixes.exists(name.endsWith)

  private def enclosingDtoContractClass(node: Node): Maybe[ClassOrInterfaceDeclaration] =
    outermostEnclosingClass(node).filter(owner => isDtoContractName(owner.getNameAsString))

  private def isDtoContractClassOrNestedBean(classDeclaration: ClassOrInterfaceDeclaration): Boolean =
    isDtoContractName(classDeclaration.getNameAsString) ||
      outermostEnclosingClass(classDeclaration).exists(owner => isDtoContractName(owner.getNameAsString))

  private def isNotNullAnnotated(fieldDeclaration: FieldDeclaration): Boolean =
    fieldDeclaration.getAnnotations.asScala.exists(_.getNameAsString == "NotNull")

  private def isContainerTypeText(typeText: String): Boolean =
    val rawType = rawTypeName(typeText)
    Set("List", "Set", "Collection", "Map", "Optional").exists(rawType.endsWith)

  private def isBooleanTypeText(typeText: String): Boolean =
    val rawType = rawTypeName(typeText)
    rawType == "boolean" || rawType.endsWith("Boolean")

  private def isNonContainerObjectType(fieldType: Type): Boolean =
    !fieldType.isPrimitiveType &&
      !fieldType.isArrayType &&
      !isBooleanTypeText(fieldType.asString) &&
      !isContainerTypeText(fieldType.asString)

  private def hasSerializedContractAnnotation(fieldDeclaration: FieldDeclaration): Boolean =
    hasAnnotation(fieldDeclaration, "Property") || hasAnnotation(fieldDeclaration, "QueryParam")

  private def serializedNamesFromField(
      fieldDeclaration: FieldDeclaration,
      ownerName: String,
      ownerIdentity: String = ""
  ): Seq[SerializedContractName] =
    val serializedNameOpt =
      annotationStringValue(fieldDeclaration, "Property")
        .map("Property" -> _)
        .orElse(annotationStringValue(fieldDeclaration, "QueryParam").map("QueryParam" -> _))

    serializedNameOpt.toChunk.flatMap { case (annotationName, serializedName) =>
      fieldDeclaration.getVariables.asScala.toSeq.map(variable =>
        SerializedContractName(
          fieldDeclaration,
          ownerName,
          variable.getNameAsString,
          serializedName,
          annotationName,
          ownerIdentity
        )
      )
    }
  end serializedNamesFromField

  private def serializedNamesFromEnumConstant(
      enumConstantDeclaration: EnumConstantDeclaration,
      ownerName: String,
      ownerIdentity: String = ""
  ): Seq[SerializedContractName] =
    annotationStringValue(enumConstantDeclaration, "Property").toChunk.map(serializedName =>
      SerializedContractName(
        enumConstantDeclaration,
        ownerName,
        enumConstantDeclaration.getNameAsString,
        serializedName,
        "Property",
        ownerIdentity
      )
    )

  private def dtoTypeNames(typeText: String): Seq[String] =
    "[A-Z][A-Za-z0-9_]*".r
      .findAllMatchIn(typeText)
      .map(_.matched)
      .filter(isRequestResponseContractName)
      .toSeq

  private def boundaryDtoTypeMatch(
      methodDeclaration: MethodDeclaration,
      dtoTypeName: String,
      ownerName: String
  ): Maybe[BoundaryDtoTypeMatch] =
    val isBoBoundary = ownerName.startsWith("BO") || methodDeclaration.getNameAsString.startsWith("bo")
    val isBoDto      = dtoTypeName.startsWith("BO")

    if isBoBoundary && !isBoDto then
      Present(
        BoundaryDtoTypeMatch(
          methodDeclaration,
          dtoTypeName,
          s"$ownerName.${methodDeclaration.getNameAsString}",
          "use a BO-specific request/response DTO"
        )
      )
    else if !isBoBoundary && isBoDto then
      Present(
        BoundaryDtoTypeMatch(
          methodDeclaration,
          dtoTypeName,
          s"$ownerName.${methodDeclaration.getNameAsString}",
          "use a non-BO/AJAX request/response DTO"
        )
      )
    else Absent
  end boundaryDtoTypeMatch

  private def boundaryDtoTypeMatches(methodDeclaration: MethodDeclaration): Seq[BoundaryDtoTypeMatch] =
    methodDeclaration
      .findAncestor(classOf[ClassOrInterfaceDeclaration])
      .toMaybe
      .toChunk
      .filter(owner => owner.getNameAsString.endsWith("WebService"))
      .flatMap { owner =>
        val ownerName       = owner.getNameAsString
        val returnTypeNames = dtoTypeNames(methodDeclaration.getType.asString)
        val parameterTypeNames =
          methodDeclaration.getParameters.asScala.toSeq.flatMap(parameter => dtoTypeNames(parameter.getType.asString))
        (returnTypeNames ++ parameterTypeNames).distinct.flatMap(boundaryDtoTypeMatch(methodDeclaration, _, ownerName))
      }

  private def isPluralLikeWord(word: String, exceptions: Set[String]): Boolean =
    NamingPlacementRules.isPluralLikeWord(word, exceptions)

  private def resourceWordsBeforeBy(resource: String): Seq[String] =
    camelWords(resource).takeWhile(_ != "By")

  private def singlePluralListMethodResource(methodName: String, exceptions: Set[String]): Maybe[String] =
    Maybe
      .when(
        methodName.startsWith("list") && methodName.length > 4 && methodName.charAt(4).isUpper
      )(methodName.stripPrefix("list"))
      .flatMap { resource =>
        val resourceWords = resourceWordsBeforeBy(resource)
        Maybe.when(resourceWords.nonEmpty && isPluralLikeWord(resourceWords.last, exceptions))(resourceWords.last)
      }

  private def singlePluralListDtoResource(className: String, exceptions: Set[String]): Maybe[String] =
    Maybe
      .fromOption(listContractDtoSuffixes.find(className.endsWith))
      .map(className.stripSuffix)
      .filter(_.nonEmpty)
      .flatMap { stem =>
        listInfixIndex(stem).map(index => stem.drop(index + "List".length))
      }
      .filter(_.nonEmpty)
      .flatMap { resource =>
        val resourceWords = resourceWordsBeforeBy(resource)
        Maybe.when(resourceWords.nonEmpty && isPluralLikeWord(resourceWords.last, exceptions))(resourceWords.last)
      }

  private def listInfixIndex(stem: String): Maybe[Int] =
    Maybe.fromOption(
      LazyList
        .iterate(stem.indexOf("List"))(index => if index < 0 then -1 else stem.indexOf("List", index + 1))
        .takeWhile(_ >= 0)
        .find(index => index + 4 < stem.length && stem.charAt(index + 4).isUpper)
    )

  private def pluralPathResources(pathValue: String, exceptions: Set[String]): Seq[String] =
    pathValue
      .split('/')
      .toSeq
      .filter(_.nonEmpty)
      .filterNot(segment => segment.startsWith(":") || (segment.startsWith("{") && segment.endsWith("}")))
      .filter(segment => segment.forall(ch => ch.isLower || ch.isDigit))
      .filter(segment => isPluralLikeWord(segment, exceptions))

  private val persistedEnumAnnotationNames = Set("DBEnumValue", "MongoEnumValue")

  private def boundaryDtoTypeFinding(context: JavaLintContext, matchResult: BoundaryDtoTypeMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "bo-boundary-dto-separation",
      message = s"${matchResult.boundaryLabel} uses '${matchResult.dtoTypeName}'; ${matchResult.expectation}"
    )
end DtoContractRules
