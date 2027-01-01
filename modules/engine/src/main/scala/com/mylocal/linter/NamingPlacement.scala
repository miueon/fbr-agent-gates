package com.mylocal.linter
import com.github.javaparser.ast.`type`.{ClassOrInterfaceType, Type}
import com.github.javaparser.ast.body.{
  ClassOrInterfaceDeclaration,
  ConstructorDeclaration,
  EnumConstantDeclaration,
  EnumDeclaration,
  FieldDeclaration,
  MethodDeclaration,
  Parameter,
  TypeDeclaration,
  VariableDeclarator
}
import com.github.javaparser.ast.expr.{
  AnnotationExpr,
  ClassExpr,
  Expression,
  FieldAccessExpr,
  IntegerLiteralExpr,
  LambdaExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr,
  ObjectCreationExpr,
  StringLiteralExpr,
  TextBlockLiteralExpr,
  ThisExpr,
  UnaryExpr,
  VariableDeclarationExpr
}
import com.github.javaparser.ast.stmt.{BlockStmt, ReturnStmt, SwitchStmt}
import com.github.javaparser.ast.{CompilationUnit, Modifier, Node}
import com.github.javaparser.resolution.declarations.ResolvedReferenceTypeDeclaration
import com.github.javaparser.resolution.types.{ResolvedReferenceType, ResolvedType}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.{EngineId, KeyComponent, SemanticIdentity, Severity}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.Files
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

enum ContainerNamingKind:
  case Optional, Map, Collection

final case class ContainerNamingMatch(
    lineNode: Node,
    variableName: String,
    typeDescription: String,
    kind: ContainerNamingKind,
    ownerLabel: String,
    expectation: String,
    severity: Severity
)

object NamingPlacementRules:
  val scanDeterministicSchemaStyle: RuleScan = (context, fileIndex, _) =>
    val hits = mutable.ArrayBuffer.empty[LintFinding]
    def report(node: Node, invariant: String, identity: Maybe[SemanticIdentity] = Absent): Unit =
      hits += LintFinding(
        context.displayPath,
        lineOf(node),
        "deterministic-schema-style",
        invariant,
        identity = identity
      )
    def snake(name: String): Boolean = name.matches("[a-z][a-z0-9]*(?:_[a-z0-9]+)*")
    val unit                         = fileIndex.compilationUnit
    unit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.foreach { owner =>
      owner.getAnnotations.asScala.filter(frameworkAnnotation(_, "core.framework.mongo.Collection")).foreach {
        annotation =>
          annotationStringValue(annotation)
            .filterNot(snake)
            .foreach(_ =>
              report(annotation, "Mongo collection name must be snake_case; plural meaning requires review")
            )
      }
      val hasCollectionAnnotation =
        owner.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.mongo.Collection"))
      val hasTableAnnotation =
        owner.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.db.Table"))
      val isInterfaceModule = context.module.path.split(':').exists(_.endsWith("-interface")) ||
        context.module.path.contains("-interface")
      val ownedSchemaPath = !context.displayPath.contains("/client/") &&
        (context.displayPath.contains("/api/") || context.displayPath.contains("/ajax/") || hasCollectionAnnotation)
      val schemaApplies = !context.displayPath.contains("/client/") &&
        (ownedSchemaPath || hasCollectionAnnotation || hasTableAnnotation) && isKnownSchema(owner)
      if schemaApplies then
        val fields = schemaFields(owner)
        if hasCollectionAnnotation then
          fields.foreach { field =>
            if isMongoForbiddenTemporalField(field) then
              field.getVariables.asScala.foreach(variable =>
                report(variable, "Mongo @Collection temporal field must be ZonedDateTime, not Instant or LocalDateTime")
              )
          }
        // 01-E: forbidden temporal suffixes At/_at are Error (configurable;
        // the default forbids At/_at and recommends Time/_time). Temporal
        // fields must not end with At (Java name) or _at (serialized name);
        // business names such as windowStart or updatedTimeFrom are allowed.
        // 01-F activation: with no configured audit groups the predicate stays
        // the landed createdTime/updatedTime names; with configured groups the
        // rule activates when any group member ending in Time is present.
        val schemaBinding = Maybe.fromOption(context.bindings.get("deterministic-schema-style"))
        val forbiddenJavaSuffixes =
          schemaBinding.flatMap(_.forbiddenJavaSuffixes).getOrElse(Set("At"))
        val forbiddenSerializedSuffixes =
          schemaBinding.flatMap(_.forbiddenSerializedSuffixes).getOrElse(Set("_at"))
        fields.foreach { field =>
          val temporal = isInstantField(field)
          if temporal then
            field.getVariables.asScala
              .filter(variable => forbiddenJavaSuffixes.exists(variable.getNameAsString.endsWith))
              .foreach(variable =>
                report(
                  variable,
                  "instant-bearing schema field must not end with At; use Time instead",
                  deterministicSchemaIdentity(
                    context,
                    fileIndex.packageName,
                    owner,
                    variable.getNameAsString,
                    "01-e-java"
                  )
                )
              )
          field.getAnnotations.asScala.foreach { annotation =>
            val property   = frameworkAnnotation(annotation, "core.framework.api.json.Property")
            val mongoField = frameworkAnnotation(annotation, "core.framework.mongo.Field")
            val column     = frameworkAnnotation(annotation, "core.framework.db.Column")
            if property || mongoField || column then
              annotationStringValue(annotation).foreach { name =>
                if property && isInterfaceModule && !snake(name) then
                  report(annotation, "DTO @Property name must be snake_case")
                if (mongoField || column) && !snake(name) then
                  report(annotation, "@Field/@Column name must be snake_case")
                if temporal && forbiddenSerializedSuffixes.exists(name.endsWith) then
                  val serializedIdentity = field.getVariables.asScala.toList match
                    case variable :: Nil =>
                      deterministicSchemaIdentity(
                        context,
                        fileIndex.packageName,
                        owner,
                        variable.getNameAsString,
                        "01-e-serialized"
                      )
                    case _ => Absent
                  report(
                    annotation,
                    "instant-bearing serialized field name must not end with _at; use _time instead",
                    serializedIdentity
                  )
              }
            end if
          }
        }
        // 01-F: audit-tail ordering, active only when an audit time field is
        // present. Present audit fields (createdBy/createdTime/updatedBy/
        // updatedTime by Java name, or the configured groups) must form a
        // contiguous tail of the non-static fields, creation group before
        // update group; members are optional and unordered within each group.
        val configuredGroups =
          schemaBinding
            .flatMap(_.auditGroups)
            .getOrElse(List(("createdBy", "createdTime"), ("updatedBy", "updatedTime")))
        val auditGroups = configuredGroups.map { case (by, time) => Set(by, time) }
        val auditNames  = auditGroups.flatten.toSet
        val fieldNames  = fields.flatMap(_.getVariables.asScala.map(_.getNameAsString))
        val hasAuditTime =
          if schemaBinding.flatMap(_.auditGroups).isDefined then
            fieldNames.exists(name => auditNames.contains(name) && name.endsWith("Time"))
          else fieldNames.exists(name => name == "createdTime" || name == "updatedTime")
        if hasAuditTime then
          val firstAudit = fieldNames.indexWhere(auditNames.contains)
          val lastAudit  = fieldNames.lastIndexWhere(auditNames.contains)
          fieldNames.zipWithIndex.foreach { case (name, index) =>
            // business field inside the audit tail
            if index > firstAudit && index < lastAudit && !auditNames.contains(name) then
              val fieldNode = fields.find(_.getVariables.asScala.exists(_.getNameAsString == name))
              fieldNode.foreach(field =>
                report(
                  field,
                  "audit fields must form a contiguous tail; business field '" + name + "' is inside the audit tail",
                  deterministicSchemaIdentity(context, fileIndex.packageName, owner, name, "01-f-tail")
                )
              )
          }
          val groupIndexes = auditGroups.map { group =>
            fieldNames.zipWithIndex.collect { case (name, i) if group.contains(name) => i }
          }
          val offenderOpt = groupIndexes.indices.find { later =>
            val earlier = groupIndexes.take(later)
            groupIndexes(later).exists(laterMin =>
              earlier.exists { earlierIndexes =>
                earlierIndexes.exists(earlierMax => laterMin < earlierMax)
              }
            )
          }
          offenderOpt.foreach { offenderGroup =>
            val offenderIndexes = groupIndexes(offenderGroup)
            val offender        = fieldNames(offenderIndexes.min)
            val fieldNode       = fields.find(_.getVariables.asScala.exists(_.getNameAsString == offender))
            val groupLabels     = auditGroups.map(_.mkString("/")).mkString(" before ")
            fieldNode.foreach(field =>
              report(
                field,
                "audit ordering: creation group (" + groupLabels + ") must precede update group; '" + offender +
                  "' appears before an earlier group's field",
                deterministicSchemaIdentity(context, fileIndex.packageName, owner, offender, "01-f-ordering")
              )
            )
          }
        end if
      end if
      owner.getFields.asScala.toSeq.sliding(2).foreach {
        case Seq(previous, next)
            if owner.getMembers.indexOf(next) == owner.getMembers.indexOf(
              previous
            ) + 1 && previous.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.inject.Inject")) &&
              next.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.inject.Inject")) =>
          val between = for
            end   <- previous.getEnd.toMaybe
            begin <- next.getBegin.toMaybe
          yield Files
            .readString(context.absolutePath)
            .linesIterator
            .slice(end.line, begin.line - 1)
            .exists(_.trim.isEmpty)
          if between.contains(true) then report(next, "consecutive @Inject fields must have no blank line between them")
        case _ => ()
      }
    }
    unit.findAll(classOf[EnumConstantDeclaration]).asScala.foreach { constant =>
      val annotations   = constant.getAnnotations.asScala.toSeq
      val matchedTokens = constant.getTokenRange.toMaybe.toChunk.flatMap(_.iterator().asScala.toSeq)
      val nameLine: Maybe[Int] = Maybe
        .fromOption(matchedTokens.find(token => token.getText == constant.getNameAsString))
        .flatMap(token => token.getRange.toMaybe)
        .map(_.begin.line)
      annotations.zipWithIndex.foreach { (annotation, index) =>
        val nextLine =
          Maybe.fromOption(annotations.lift(index + 1)).flatMap(_.getBegin.toMaybe).map(_.line).orElse(nameLine)
        val endLine = annotation.getEnd.toMaybe.map(_.line)
        if endLine.zip(nextLine).exists((end, next) => next != end + 1) then
          report(annotation, "enum annotation must occupy its own line directly above the next annotation or constant")
      }
    }
    fileIndex.methodDeclarations.foreach { method =>
      method.getBody.toMaybe.foreach { body =>
        body.getBegin.toMaybe.foreach { begin =>
          val line =
            Maybe
              .fromOption(Files.readString(context.absolutePath).linesIterator.drop(begin.line - 1).nextOption())
              .getOrElse("")
          if line.trim.matches("\\)\\s*\\{\\s*") then
            report(method, "method declaration must keep ) { on the last parameter line")
        }
      }
    }
    hits.toSeq

  val scanNoNarrativeClassJavadoc: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDecl =>
      for
        comment <- classDecl.getJavadocComment.toMaybe.toChunk
        if narrativeJavadocRestates(comment.getContent, classDecl.getNameAsString)
      yield LintFinding(
        file = context.displayPath,
        line = lineOf(classDecl),
        rule = "no-narrative-class-javadoc",
        message =
          s"class Javadoc for '${classDecl.getNameAsString}' only restates its own name. Decision question: which invariant, ownership boundary, lifecycle or failure behaviour does a reader need that the name cannot carry? State that, or drop the comment",
        severity = Severity.Warning
      )
    }

  val scanClosedSetStringState: RuleScan = (context, fileIndex, _) =>
    literalComparisonTargets(fileIndex.compilationUnit).toSeq
      .filter { case (_, literals) => literals.size >= 3 }
      .sortBy(_._1)
      .map { case (name, literals) =>
        val sample = literals.toSeq.sorted.take(4).map(literal => s"\"$literal\"").mkString(", ")
        LintFinding(
          file = context.displayPath,
          line = lineOf(fileIndex.compilationUnit),
          rule = "advisory-closed-set-string-state",
          message =
            s"'$name' is compared against ${literals.size} literal values ($sample). Decision question: is this set closed and owned here, so an enum would make the alternatives typed and exhaustive, or is it genuinely open/extensible external input whose contract belongs in documentation and validation?",
          severity = Severity.Warning
        )
      }

  val scanFullyQualifiedNames: RuleScan = (context, fileIndex, _) =>
    // 05: exemption for actual simple-name collisions — a fully-qualified use whose
    // simple name collides with another type declared or imported in the file is
    // necessary qualification, not an unnecessary one.
    val declaredAndImportedNames = simpleTypeNamesIn(fileIndex)
    def isActualSimpleNameCollision(qualifiedText: String): Boolean =
      identifierSegments(qualifiedText).lastOption.exists(simpleName =>
        simpleName != qualifiedText &&
          declaredAndImportedNames.filter(_ == simpleName).size > 1
      )
    // 05: exemption for accesses proven to start from a variable — `zoneOffset.UTC`
    // where zoneOffset is a local/field/parameter with a lowercase first segment.
    val typeFindings = fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceType]).asScala.toSeq.collect {
      case classOrInterfaceType
          if classOrInterfaceType.getScope.isPresent &&
            !isMethodReferenceScopeType(classOrInterfaceType) &&
            !isVariableRootedScope(classOrInterfaceType.getScope.get, fileIndex) &&
            looksLikeFullyQualifiedTypeOwnerText(classOrInterfaceType.getNameWithScope) &&
            !isActualSimpleNameCollision(classOrInterfaceType.getNameWithScope) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(classOrInterfaceType),
          rule = "no-fully-qualified-names-in-code",
          message = s"use imports instead of fully-qualified type '${classOrInterfaceType.getNameWithScope}'"
        )
    }

    val methodOwnerFindings = fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
      case methodCallExpr
          if methodCallExpr.getScope.toMaybe.exists(scope =>
            looksLikeFullyQualifiedTypeOwnerText(scope.toString) &&
              !isVariableRootedScope(scope, fileIndex) &&
              !isActualSimpleNameCollision(scope.toString)
          ) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(methodCallExpr),
          rule = "no-fully-qualified-names-in-code",
          message =
            s"use imports instead of fully-qualified owner '${methodCallExpr.getScope.get}' in '${methodCallExpr.getNameAsString}(...)'"
        )
    }

    val methodReferenceFindings =
      fileIndex.compilationUnit.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.collect {
        case methodReferenceExpr
            if looksLikeFullyQualifiedTypeOwnerText(methodReferenceExpr.getScope.toString) &&
              !isVariableRootedScope(methodReferenceExpr.getScope, fileIndex) &&
              !isActualSimpleNameCollision(methodReferenceExpr.getScope.toString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(methodReferenceExpr),
            rule = "no-fully-qualified-names-in-code",
            message =
              s"use imports instead of fully-qualified owner '${methodReferenceExpr.getScope}' in method reference"
          )
      }

    val fieldAccessFindings = fileIndex.compilationUnit.findAll(classOf[FieldAccessExpr]).asScala.toSeq.collect {
      case fieldAccessExpr
          if !isMethodScope(fieldAccessExpr) &&
            fieldAccessExpr.getParentNode.toMaybe.forall(!_.isInstanceOf[FieldAccessExpr]) &&
            !isVariableRootedScope(fieldAccessExpr.getScope, fileIndex) &&
            looksLikeFullyQualifiedMemberAccessText(fieldAccessExpr.toString) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(fieldAccessExpr),
          rule = "no-fully-qualified-names-in-code",
          message = s"use imports instead of fully-qualified member access '${fieldAccessExpr}'"
        )
    }

    (typeFindings ++ methodOwnerFindings ++ methodReferenceFindings ++ fieldAccessFindings)
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val fullyQualifiedNamesApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath)

  val scanContainerTypePostfixNaming: RuleScan = (context, fileIndex, _) =>
    val privateFieldMatches =
      fileIndex.compilationUnit.findAll(classOf[FieldDeclaration]).asScala.toSeq.flatMap { fieldDeclaration =>
        Maybe
          .when(fieldDeclaration.isPrivate) {
            fieldDeclaration.getVariables.asScala.toSeq
              .flatMap(variable => containerNamingMatch(context, variable, "private field"))
          }
          .getOrElse(Nil)
      }

    val localVariableMatches =
      fileIndex.compilationUnit.findAll(classOf[VariableDeclarationExpr]).asScala.toSeq.flatMap {
        variableDeclarationExpr =>
          variableDeclarationExpr.getVariables.asScala.toSeq
            .flatMap(variable => containerNamingMatch(context, variable, "local variable"))
      }

    val parameterMatches =
      fileIndex.compilationUnit.findAll(classOf[Parameter]).asScala.toSeq.flatMap { parameter =>
        val inMethodOrConstructor = parameter.getParentNode.toMaybe.exists {
          case _: MethodDeclaration      => true
          case _: ConstructorDeclaration => true
          case _                         => false
        }
        val boundParameter =
          hasAnnotation(parameter, "QueryParam") || hasAnnotation(parameter, "PathParam") ||
            hasAnnotation(parameter, "Path")
        val inWebServiceInterface =
          parameter
            .findAncestor(classOf[ClassOrInterfaceDeclaration])
            .toMaybe
            .exists(owner => owner.isInterface && owner.getNameAsString.endsWith("WebService"))
        Maybe
          .when(inMethodOrConstructor && !boundParameter && !inWebServiceInterface) {
            containerNamingMatchForParameter(context, parameter, "parameter")
          }
          .flatten
          .toChunk
      }

    (privateFieldMatches ++ localVariableMatches ++ parameterMatches).map(containerNamingFinding(context, _))

  val containerTypePostfixNamingApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath) && !context.displayPath.contains("/src/test/java/")

  val scanNoRawJdkConcurrency: RuleScan = (context, fileIndex, _) =>
    val methodFindings = fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val scopeText = call.getScope.toMaybe.map(_.toString).getOrElse("")
      val isRaw =
        rawJdkConcurrencyMethodNames.contains(call.getNameAsString) ||
          (rawJdkExecutorFactoryNames.contains(call.getNameAsString) && scopeText.endsWith("Executors")) ||
          (call.getNameAsString == "mapConcurrent" && scopeText.contains("Gatherers")) ||
          isParallelStreamCall(call) ||
          isTrueParallelStreamSupportCall(call)
      Maybe
        .when(isRaw)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "no-raw-jdk-concurrency",
            message =
              s"raw JDK concurrency '${call.getNameAsString}' runs outside core-ng's Executor and loses ScopedValue ActionLogContext (structured Kibana logs); inject core.framework.async.Executor and use executor.submit(...)"
          )
        )
        .toChunk
    }
    val creationFindings =
      fileIndex.compilationUnit.findAll(classOf[ObjectCreationExpr]).asScala.toSeq.flatMap { creation =>
        val simpleName = creation.getType.getNameAsString
        Maybe
          .when(rawJdkConcurrencyTypeNames.contains(simpleName))(
            LintFinding(
              file = context.displayPath,
              line = lineOf(creation),
              rule = "no-raw-jdk-concurrency",
              message =
                s"'new $simpleName' runs outside core-ng's Executor and loses ScopedValue ActionLogContext (structured Kibana logs); inject core.framework.async.Executor and use executor.submit(...)"
            )
          )
          .toChunk
      }
    methodFindings ++ creationFindings

  val noRawJdkConcurrencyApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val scanLoggerFieldShape: RuleScan = (context, fileIndex, _) =>
    fileIndex.fieldDeclarations.flatMap { field =>
      field.getElementType match
        case classType: ClassOrInterfaceType if classType.getNameAsString == "Logger" =>
          val enclosingType = field.findAncestor(classOf[TypeDeclaration[?]]).toMaybe.collect {
            case classDecl: ClassOrInterfaceDeclaration => classDecl
          }
          val staticAllowed = enclosingType.exists(
            ServiceTopologyRules.ownerShapeOf(_, context) == ServiceTopologyRules.OwnerShape.StaticNamespace
          )
          val expectedFieldName = if staticAllowed then "LOGGER" else "logger"
          val violations =
            (if !staticAllowed && field.getModifiers.asScala.exists(_.getKeyword == Modifier.Keyword.STATIC) then
               Seq("static")
             else Nil) ++
              field.getVariables.asScala.toSeq
                .filterNot(_.getNameAsString == expectedFieldName)
                .map(variable => s"misnamed '${variable.getNameAsString}'") ++
              foreignLoggerClassLiteral(field).toChunk
          if violations.nonEmpty then
            val violationText = violations.mkString(", ")
            Seq(
              LintFinding(
                file = context.displayPath,
                line = lineOf(field),
                rule = "logger-field-shape",
                message =
                  if staticAllowed then
                    s"logger field violates core-ng shape ($violationText); static-only namespace owners use 'private static final Logger LOGGER = LoggerFactory.getLogger(<EnclosingClass>.class)'"
                  else
                    s"logger field violates core-ng shape ($violationText); use 'private final Logger logger = LoggerFactory.getLogger(<EnclosingClass>.class)'"
              )
            )
          else Nil
        case _ => Nil
    }

  val loggerFieldShapeApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val scanServiceOwnerNamingGrammar: RuleScan = (context, fileIndex, _) =>
    if !ServiceTopologyRules.isServicePackageName(fileIndex.packageName) then Nil
    else
      val vocabulary =
        Maybe
          .fromOption(context.bindings.get("service-owner-naming-grammar"))
          .flatMap(_.staticPostfixes)
          .getOrElse(approvedStaticNamespacePostfixes)
      fileIndex.compilationUnit.getTypes.asScala.toSeq
        .collect {
          case classDecl: ClassOrInterfaceDeclaration if !classDecl.isInterface => classDecl
        }
        .flatMap { classDecl =>
          val name = classDecl.getNameAsString
          if name.endsWith("Exception") then Nil
          else
            ServiceTopologyRules.ownerShapeOf(classDecl, context) match
              case ServiceTopologyRules.OwnerShape.ManagedOwner if !name.endsWith("Service") =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"managed core-ng owner '$name' under a service package is proven managed by @Inject/bind evidence but does not end with 'Service'; under service/** the Service postfix is the ownership signal separating managed application objects from static namespaces",
                    identity =
                      serviceOwnerIdentity(context, fileIndex.packageName, name, "managed-owner-missing-service")
                  )
                )
              case ServiceTopologyRules.OwnerShape.StaticNamespace if name.endsWith("Service") =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package ends with 'Service'; the Service postfix is reserved for managed core-ng application objects, so the name misstates its ownership - rename with an approved semantic postfix (e.g. Parser, Converter, Helper)",
                    identity =
                      serviceOwnerIdentity(context, fileIndex.packageName, name, "static-namespace-service-postfix")
                  )
                )
              case ServiceTopologyRules.OwnerShape.StaticNamespace if !hasApprovedNamespacePostfix(name, vocabulary) =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package lacks an approved semantic postfix; approved vocabulary: ${vocabulary.toSeq.sorted.mkString(", ")}",
                    severity = subcheckSeverityOf(
                      context,
                      "service-owner-naming-grammar",
                      "static-namespace-missing-postfix",
                      ConfiguredSeverity.Warning
                    ).getOrElse(Severity.Warning),
                    identity =
                      serviceOwnerIdentity(context, fileIndex.packageName, name, "static-namespace-missing-postfix")
                  )
                )
              case _ => Nil
          end if
        }

  val serviceOwnerNamingGrammarApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  val scanNoRedundantEnumNameAccessor: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq.flatMap { enumDeclaration =>
      Maybe
        .when(enumDeclaration.getImplementedTypes.isEmpty) {
          enumDeclaration.getMethods.asScala.toSeq.flatMap { methodDeclaration =>
            Maybe
              .when(
                Set("value", "code", "getValue", "getCode").contains(methodDeclaration.getNameAsString) &&
                  methodDeclaration.getParameters.isEmpty &&
                  rawTypeText(methodDeclaration.getType.asString) == "String" &&
                  returnsNameCall(methodDeclaration)
              ) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(methodDeclaration),
                  rule = "no-redundant-enum-name-accessor",
                  message =
                    s"enum accessor '${methodDeclaration.getNameAsString}()' in '${enumDeclaration.getNameAsString}' only returns 'name()'; preserve the Enum type and use the framework-native enum codec at call sites instead of blanket String conversion, and delete the redundant alias (an accessor required by an implemented interface contract is allowed)"
                )
              }
              .toChunk
          }
        }
        .getOrElse(Nil)
    }

  val noRedundantEnumNameAccessorApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanPreferCorengCollectionConstructors: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ObjectCreationExpr]).asScala.toSeq.flatMap { creation =>
      val classType = creation.getType
      val replacement = (classType.getNameAsString, creation.getArguments.size()) match
        case ("ArrayList", 0)                              => Present("Lists.newArrayList()")
        case ("HashMap", 0)                                => Present("Maps.newHashMap()")
        case ("HashMap", 1) if isIntLiteralSized(creation) => Present("Maps.newHashMapWithExpectedSize(n)")
        case _                                             => Absent
      replacement.toChunk.map(replacementText =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(creation),
          rule = "prefer-coreng-collection-constructors",
          message =
            s"'new ${classType.getNameAsString}' bypasses core-ng collection utilities; use $replacementText instead"
        )
      )
    }

  val preferCorengCollectionConstructorsApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  val scanPreferStringsFormat: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val scopeText = call.getScope.toMaybe.map(_.toString).getOrElse("")
      val firstArgIsLiteral = call.getArguments.size() > 0 && (call.getArgument(0) match
        case _: LiteralStringValueExpr => true
        case _                         => false)
      Maybe
        .when(call.getNameAsString == "format" && scopeText == "String" && firstArgIsLiteral)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "prefer-strings-format",
            message =
              "String.format uses %-style placeholders; prefer core-ng Strings.format(\"... {} ...\", args) for SLF4J-style consistency"
          )
        )
        .toChunk
    }

  val preferStringsFormatApplicable: JavaLintContext => Boolean = context => isPlacementGatePath(context.displayPath)

  val defaultPluralExceptions: Set[String] = Set("media")

  def isPluralLikeWord(word: String, exceptions: Set[String]): Boolean =
    val normalizedWord = word.toLowerCase
    !exceptions.contains(normalizedWord) &&
    (irregularPluralNames.contains(normalizedWord) ||
      (normalizedWord.endsWith("s") &&
        !normalizedWord.endsWith("ss") &&
        !singularSWordAllowlist.contains(normalizedWord)))

  private def isPluralLikeName(name: String, exceptions: Set[String]): Boolean =
    camelWords(name).lastOption.exists(word => isPluralLikeWord(word, exceptions))

  private def identifierStartsLower(value: String): Boolean =
    value.headOption.exists(_.isLower)

  private def identifierStartsUpper(value: String): Boolean =
    value.headOption.exists(_.isUpper)

  private def identifierSegments(value: String): Seq[String] =
    value.split("\\.").toSeq.filter(_.nonEmpty)

  private def isIdentifier(value: String): Boolean =
    value.nonEmpty &&
      (value.head.isLetter || value.head == '_') &&
      value.forall(ch => ch.isLetterOrDigit || ch == '_' || ch == '$')

  private def looksLikeFullyQualifiedTypeOwnerText(value: String): Boolean =
    val segments       = identifierSegments(value)
    val firstTypeIndex = segments.indexWhere(identifierStartsUpper)

    segments.size >= 2 &&
    firstTypeIndex >= 1 &&
    segments.take(firstTypeIndex).forall(identifierStartsLower) &&
    segments.drop(firstTypeIndex).forall(isIdentifier)

  private def looksLikeFullyQualifiedMemberAccessText(value: String): Boolean =
    val segments = identifierSegments(value)
    segments.size >= 3 &&
    looksLikeFullyQualifiedTypeOwnerText(segments.dropRight(1).mkString(".")) &&
    isIdentifier(segments.last)

  // 05: a scope expression starting from a lowercase identifier is a variable-rooted
  // access (local, field or parameter), proven by syntax; only type-shaped scopes
  // (lowercase package segments then an Upper type segment) are fully-qualified owners.
  private def isVariableRootedScope(scope: Node, fileIndex: JavaLintFileIndex): Boolean = scope match
    case nameExpr: NameExpr =>
      declaredVariableNames(fileIndex).contains(nameExpr.getNameAsString)
    case fieldAccessExpr: FieldAccessExpr =>
      val name = fieldAccessExpr.getNameAsString
      if name == "*" then false else isVariableRootedScope(fieldAccessExpr.getScope, fileIndex)
    case classOrInterfaceType: ClassOrInterfaceType =>
      val segments = identifierSegments(classOrInterfaceType.toString)
      segments.length == 1 && segments.headOption.exists(identifierStartsLower) &&
      declaredVariableNames(fileIndex).contains(segments.head)
    case _ => false

  // 05: variable names declared anywhere in the file (locals, parameters, fields,
  // resources). A scope rooted at one of these is proven to start from a variable.
  private def declaredVariableNames(fileIndex: JavaLintFileIndex): Set[String] =
    fileIndex.compilationUnit
      .findAll(classOf[VariableDeclarator])
      .asScala
      .map(_.getNameAsString)
      .toSet

  private def simpleTypeNamesIn(fileIndex: JavaLintFileIndex): Set[String] =
    val declared = fileIndex.compilationUnit
      .findAll(classOf[TypeDeclaration[?]])
      .asScala
      .map(_.getNameAsString)
      .toSet
    val imported = fileIndex.compilationUnit.getImports.asScala.toSeq
      .filterNot(importDeclaration => importDeclaration.isAsterisk || importDeclaration.isStatic)
      .map(importDeclaration => identifierSegments(importDeclaration.getNameAsString).last)
      .toSet
    declared ++ imported

  private def isMethodScope(node: Node): Boolean =
    node.getParentNode.toMaybe.exists {
      case parentMethodCall: MethodCallExpr =>
        parentMethodCall.getScope.toMaybe.contains(node)
      case parentMethodReference: MethodReferenceExpr =>
        parentMethodReference.getScope == node
      case _ =>
        false
    }

  private def isMethodReferenceScopeType(node: Node): Boolean =
    node.getParentNode.toMaybe.exists(_.getParentNode.toMaybe.exists(_.isInstanceOf[MethodReferenceExpr]))

  private def containerKindOfResolved(resolved: ResolvedType): Maybe[ContainerNamingKind] =
    resolved match
      case referenceType: ResolvedReferenceType =>
        referenceType.getTypeDeclaration.toMaybe.flatMap(containerKindOfDeclaration)
      case _ =>
        Absent

  private def containerKindOfDeclaration(
      declaration: ResolvedReferenceTypeDeclaration
  ): Maybe[ContainerNamingKind] =
    val qualifiedNames = Result
      .catching[Throwable] {
        declaration.getQualifiedName +: declaration.getAllAncestors.asScala.toSeq
          .flatMap(ancestor => ancestor.getTypeDeclaration.toMaybe)
          .map(_.getQualifiedName)
      }
      .toMaybe
      .getOrElse(Seq(declaration.getQualifiedName))
    if qualifiedNames.contains("java.util.Optional") then Present(ContainerNamingKind.Optional)
    else if qualifiedNames.contains("java.util.Map") then Present(ContainerNamingKind.Map)
    else if qualifiedNames.contains("java.util.Collection") then Present(ContainerNamingKind.Collection)
    else Absent

  private def containerKindOfDeclaredText(typeText: String): Maybe[ContainerNamingKind] =
    rawTypeName(typeText) match
      case "java.util.Optional"   => Present(ContainerNamingKind.Optional)
      case "java.util.Map"        => Present(ContainerNamingKind.Map)
      case "java.util.Collection" => Present(ContainerNamingKind.Collection)
      case _                      => Absent

  private def containerNamingMatch(
      context: JavaLintContext,
      variable: VariableDeclarator,
      ownerLabel: String
  ): Maybe[ContainerNamingMatch] =
    containerNamingMatchFor(context, variable, variable.getNameAsString, variable.getType, ownerLabel)

  private def containerNamingMatchFor(
      context: JavaLintContext,
      lineNode: Node,
      variableName: String,
      declaredType: Type,
      ownerLabel: String
  ): Maybe[ContainerNamingMatch] =
    val binding    = Maybe.fromOption(context.bindings.get("container-type-postfix-naming"))
    val exceptions = binding.flatMap(_.pluralExceptions).getOrElse(defaultPluralExceptions)
    Maybe
      .when(!isAllCapsConstant(variableName)) {
        val resolved = Result.catching[Throwable](declaredType.resolve()).toMaybe
        val kind = resolved
          .flatMap(containerKindOfResolved)
          .orElse(containerKindOfDeclaredText(declaredType.asString))
        val typeDescription = resolved
          .flatMap(resolvedType => Result.catching[Throwable](resolvedType.describe()).toMaybe)
          .getOrElse(declaredType.asString)
        kind.flatMap { kind =>
          val (subcheck, defaultSeverity) = kind match
            case ContainerNamingKind.Optional   => ("optional", ConfiguredSeverity.Error)
            case ContainerNamingKind.Map        => ("map", ConfiguredSeverity.Error)
            case ContainerNamingKind.Collection => ("collection", ConfiguredSeverity.Warning)
          subcheckSeverityOf(context, "container-type-postfix-naming", subcheck, defaultSeverity).flatMap { severity =>
            val (conforms, expectation) = kind match
              case ContainerNamingKind.Optional =>
                val postfix = binding.flatMap(_.containerOptionalPostfix).getOrElse("Opt")
                (variableName.endsWith(postfix), s"rename with an $postfix suffix")
              case ContainerNamingKind.Map =>
                val postfix = binding.flatMap(_.containerMapPostfix).getOrElse("Map")
                (variableName.endsWith(postfix), s"rename with a $postfix suffix")
              case ContainerNamingKind.Collection =>
                (isPluralLikeName(variableName, exceptions), "rename to a plural-like collection name")
            Maybe.when(!conforms) {
              ContainerNamingMatch(lineNode, variableName, typeDescription, kind, ownerLabel, expectation, severity)
            }
          }
        }
      }
      .flatten
  end containerNamingMatchFor

  private def containerNamingMatchForParameter(
      context: JavaLintContext,
      parameter: Parameter,
      ownerLabel: String
  ): Maybe[ContainerNamingMatch] =
    containerNamingMatchFor(context, parameter, parameter.getNameAsString, parameter.getType, ownerLabel)
  end containerNamingMatchForParameter

  private def returnsNameCall(methodDeclaration: MethodDeclaration): Boolean =
    methodDeclaration.getBody.toMaybe.exists { body =>
      body.getStatements.asScala.toSeq match
        case Seq(returnStmt: ReturnStmt) =>
          returnStmt.getExpression.toMaybe.exists {
            case call: MethodCallExpr =>
              call.getNameAsString == "name" && call.getArguments.isEmpty &&
              call.getScope.toMaybe.forall(_.isInstanceOf[ThisExpr])
            case _ => false
          }
        case _ => false
    }

  private def containerNamingFinding(context: JavaLintContext, matchResult: ContainerNamingMatch): LintFinding =
    val subcheck = matchResult.kind match
      case ContainerNamingKind.Optional   => "optional"
      case ContainerNamingKind.Map        => "map"
      case ContainerNamingKind.Collection => "collection"
    val identity =
      if matchResult.ownerLabel == "local variable" then
        JavaLintKeyProviders.localScopeIdentity(context, matchResult.lineNode, matchResult.variableName, subcheck)
      else Absent
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "container-type-postfix-naming",
      message =
        s"${matchResult.ownerLabel} '${matchResult.variableName}' has type '${matchResult.typeDescription}'; ${matchResult.expectation}",
      severity = matchResult.severity,
      identity = identity
    )

  private val narrativeDocStopWords = Set(
    "the",
    "a",
    "an",
    "this",
    "that",
    "of",
    "for",
    "and",
    "or",
    "is",
    "are",
    "be",
    "to",
    "in",
    "on",
    "with",
    "by",
    "class",
    "interface",
    "record",
    "represents",
    "represent",
    "holds",
    "hold",
    "contains",
    "contain",
    "wraps",
    "wrap",
    "simple",
    "basic",
    "plain",
    "general",
    "model",
    "data",
    "object",
    "wrapper",
    "holder",
    "entry",
    "item"
  )

  private def narrativeJavadocRestates(content: String, className: String): Boolean =
    val withoutTags = content.linesIterator.filterNot(_.trim.startsWith("@")).mkString(" ")
    val withoutHtml = withoutTags.replaceAll("<[^>]*>", " ")
    val words       = """\b[a-zA-Z]{2,}\b""".r.findAllIn(withoutHtml).map(_.toLowerCase).toSet
    words.nonEmpty && words.subsetOf(camelWords(className).map(_.toLowerCase).toSet ++ narrativeDocStopWords)

  private def stringLiteralValue(expression: Expression): Maybe[String] =
    expression match
      case literal: StringLiteralExpr    => Present(literal.getValue)
      case literal: TextBlockLiteralExpr => Present(literal.getValue)
      case _                             => Absent

  private val stringComparisonMethodNames = Set("equals", "equalsIgnoreCase")

  private def literalComparisonTargets(compilationUnit: CompilationUnit): Map[String, Set[String]] =
    val comparisons = compilationUnit
      .findAll(classOf[MethodCallExpr])
      .asScala
      .toSeq
      .filter(call => stringComparisonMethodNames.contains(call.getNameAsString))
      .flatMap { call =>
        val argument = Maybe.fromOption(call.getArguments.asScala.headOption)
        val scope    = call.getScope.toMaybe
        val literalOnRight = for
          value    <- argument.flatMap(stringLiteralValue).toChunk
          receiver <- scope.flatMap(directReceiverName).toChunk
        yield receiver -> value
        val literalOnLeft = for
          value    <- scope.flatMap(stringLiteralValue).toChunk
          receiver <- argument.flatMap(directReceiverName).toChunk
        yield receiver -> value
        literalOnRight ++ literalOnLeft
      }
    val switchCases = compilationUnit.findAll(classOf[SwitchStmt]).asScala.toSeq.flatMap { switchStmt =>
      directReceiverName(switchStmt.getSelector).toChunk.flatMap { name =>
        switchStmt.getEntries.asScala.toSeq.flatMap { entry =>
          entry.getLabels.asScala.toSeq.flatMap(stringLiteralValue).map(literal => name -> literal)
        }
      }
    }
    (comparisons ++ switchCases).groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
  end literalComparisonTargets

  private def qualifiedSyntaxName(node: Node, writtenName: String): Maybe[String] =
    if writtenName.contains(".") then Present(writtenName)
    else
      node.findCompilationUnit().toMaybe.flatMap { unit =>
        val shadowed = unit.findAll(classOf[TypeDeclaration[?]]).asScala.exists(_.getNameAsString == writtenName)
        Maybe
          .when(!shadowed) {
            Maybe.fromOption(
              unit.getImports.asScala
                .filterNot(_.isAsterisk)
                .map(_.getNameAsString)
                .find(_.endsWith(s".$writtenName"))
            )
          }
          .flatten
      }

  private def frameworkAnnotation(annotation: AnnotationExpr, qualifiedName: String): Boolean =
    qualifiedSyntaxName(annotation, annotation.getNameAsString).contains(qualifiedName)

  private def schemaFields(owner: ClassOrInterfaceDeclaration): Seq[FieldDeclaration] =
    owner.getFields.asScala.toSeq.filterNot(_.isStatic)

  private def isKnownSchema(owner: ClassOrInterfaceDeclaration): Boolean =
    owner.getAnnotations.asScala.exists(annotation =>
      frameworkAnnotation(annotation, "core.framework.mongo.Collection") ||
        frameworkAnnotation(annotation, "core.framework.db.Table")
    ) ||
      schemaFields(owner).exists(
        _.getAnnotations.asScala.exists(frameworkAnnotation(_, "core.framework.api.json.Property"))
      )

  private def isInstantField(field: FieldDeclaration): Boolean =
    val temporalTypes =
      Set("java.time.Instant", "java.time.ZonedDateTime", "java.time.OffsetDateTime", "java.time.LocalDateTime")
    field.getElementType.isClassOrInterfaceType &&
    field.getElementType.asClassOrInterfaceType().getTypeArguments.isEmpty &&
    field.getVariables.asScala.forall(!_.getType.isArrayType) &&
    qualifiedSyntaxName(field, field.getElementType.asString).exists(temporalTypes.contains)

  private def isMongoForbiddenTemporalField(field: FieldDeclaration): Boolean =
    val forbiddenTypes = Set("java.time.Instant", "java.time.LocalDateTime")
    field.getElementType.isClassOrInterfaceType &&
    field.getElementType.asClassOrInterfaceType().getTypeArguments.isEmpty &&
    field.getVariables.asScala.forall(!_.getType.isArrayType) &&
    qualifiedSyntaxName(field, field.getElementType.asString).exists(forbiddenTypes.contains)

  private val rawJdkConcurrencyMethodNames = Set("supplyAsync", "runAsync", "parallelStream")

  private val rawJdkExecutorFactoryNames = Set(
    "newFixedThreadPool",
    "newCachedThreadPool",
    "newSingleThreadExecutor",
    "newScheduledThreadPool",
    "newWorkStealingPool",
    "newVirtualThreadPerTaskExecutor"
  )

  private val rawJdkConcurrencyTypeNames =
    Set("Thread", "ForkJoinPool", "ThreadPoolExecutor", "ScheduledThreadPoolExecutor")

  // Stream.parallel(): no-arg `parallel` on a scope that is itself a stream source or pipeline
  private def isParallelStreamCall(call: MethodCallExpr): Boolean =
    call.getNameAsString == "parallel" &&
      call.getArguments.isEmpty &&
      call.getScope.toMaybe.exists { scope =>
        val scopeText = scope.toString
        scopeText.contains(".stream()") ||
        scopeText.contains(".parallelStream()") ||
        scopeText.startsWith("Stream.") ||
        (scope.isInstanceOf[MethodCallExpr] && scope.asInstanceOf[MethodCallExpr].getNameAsString == "stream")
      }

  // StreamSupport.stream(spliterator, true): the literal `true` opts into the common ForkJoinPool
  private def isTrueParallelStreamSupportCall(call: MethodCallExpr): Boolean =
    call.getNameAsString == "stream" &&
      call.getArguments.size == 2 &&
      call.getScope.toMaybe.exists(scope =>
        scope.toString == "StreamSupport" || scope.toString.endsWith(".StreamSupport")
      ) &&
      call.getArgument(1).isInstanceOf[com.github.javaparser.ast.expr.BooleanLiteralExpr] &&
      call.getArgument(1).asBooleanLiteralExpr().getValue

  private def foreignLoggerClassLiteral(field: FieldDeclaration): Maybe[String] =
    val enclosingName = field.findAncestor(classOf[TypeDeclaration[?]]).toMaybe.map(_.getNameAsString)
    Maybe
      .fromOption(
        field.getVariables.asScala.toSeq
          .flatMap(_.getInitializer.toMaybe)
          .collectFirst {
            case call: MethodCallExpr if call.getNameAsString == "getLogger" && call.getArguments.size() == 1 =>
              call.getArgument(0) match
                case classExpr: ClassExpr =>
                  classExpr.getType match
                    case classType: ClassOrInterfaceType =>
                      val ownerName = classType.getNameAsString
                      enclosingName
                        .filter(_ != ownerName)
                        .map(name => s"getLogger(${ownerName}.class) does not reference enclosing '$name'")
                    case _ => Absent
                case _ => Absent
          }
      )
      .flatten
  end foreignLoggerClassLiteral

  private val approvedStaticNamespacePostfixes = Set(
    "Parser",
    "Classifier",
    "Converter",
    "Mapper",
    "Factory",
    "Resolver",
    "Formatter",
    "Validator",
    "Normalizer",
    "Matcher",
    "Extractor",
    "Calculator",
    "Capturer",
    "Preparer",
    "Codec",
    "Helper",
    "Util",
    "Utils",
    "Builder",
    "Renderer",
    "Checker",
    "Verifier",
    "Assembler",
    "Detector",
    "Selector"
  )

  private def hasApprovedNamespacePostfix(name: String, vocabulary: Set[String]): Boolean =
    vocabulary.exists(name.endsWith)

  private def serviceOwnerIdentity(
      context: JavaLintContext,
      packageName: String,
      typeName: String,
      subcheck: String
  ): Maybe[SemanticIdentity] = Present(
    SemanticIdentity(
      engine = EngineId.JavaLint,
      ruleId = "service-owner-naming-grammar",
      module = context.module.path,
      components = List(
        KeyComponent("type", typeName),
        KeyComponent("subcheck", subcheck),
        KeyComponent("package", packageName)
      )
    )
  )

  private def deterministicSchemaIdentity(
      context: JavaLintContext,
      packageName: String,
      owner: ClassOrInterfaceDeclaration,
      fieldName: String,
      subcheck: String
  ): Maybe[SemanticIdentity] =
    val ownerNames   = mutable.ListBuffer.empty[String]
    var cursor: Node = owner
    var done         = false
    while !done do
      cursor match
        case declaration: ClassOrInterfaceDeclaration =>
          ownerNames.prepend(declaration.getNameAsString)
          cursor.getParentNode.toMaybe match
            case Present(parent) => cursor = parent
            case Absent          => done = true
        case _ => done = true
    Maybe.when(packageName.nonEmpty && fieldName.nonEmpty && ownerNames.nonEmpty && ownerNames.forall(_.nonEmpty))(
      SemanticIdentity(
        engine = EngineId.JavaLint,
        ruleId = "deterministic-schema-style",
        module = context.module.path,
        components = List(
          KeyComponent("field", fieldName),
          KeyComponent("subcheck", subcheck),
          KeyComponent("type", s"$packageName.${ownerNames.mkString(".")}")
        )
      )
    )
  end deterministicSchemaIdentity

  private def isIntLiteralSized(creation: ObjectCreationExpr): Boolean =
    creation.getArgument(0) match
      case _: IntegerLiteralExpr => true
      case unaryExpr: UnaryExpr =>
        unaryExpr.getExpression match
          case _: IntegerLiteralExpr => true
          case _                     => false
      case _ => false
  val noCollectionInInnerPackageApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoCollectionInInnerPackage: RuleScan = (context, fileIndex, _) =>
    val packageSegments = fileIndex.packageName.split('.').toSeq.filter(_.nonEmpty)
    if isInnerDomainPackage(packageSegments) then
      val resolution = annotationNameResolution(fileIndex.compilationUnit)
      fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { owner =>
        Maybe
          .when(
            hasResolvedAnnotation(
              owner.getAnnotations.asScala.toSeq,
              resolution,
              "core.framework.mongo.Collection"
            )
          )(
            LintFinding(
              file = context.displayPath,
              line = lineOf(owner),
              rule = "no-collection-in-inner-package",
              message =
                s"@Collection entity '${owner.getNameAsString}' must not live in an inner domain package (${fileIndex.packageName}); move it to the domain root or its owning business subpackage"
            )
          )
          .toChunk
      }
    else Nil
    end if

  private def isInnerDomainPackage(packageSegments: Seq[String]): Boolean =
    val domainIndex = packageSegments.indexOf("domain")
    domainIndex >= 0 && packageSegments.drop(domainIndex + 1).contains("inner")

  val noBlankLineBetweenEnumConstantsApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val defaultSchedulerAccessors: Set[String] = Set("schedule", "ptTimeSchedule")

  val scanSchedulerLambdaJob: RuleScan = (context, fileIndex, _) =>
    val accessors = Maybe
      .fromOption(context.bindings.get("scheduler-job-must-be-named-class"))
      .flatMap(_.schedulerAccessors)
      .getOrElse(defaultSchedulerAccessors)
    fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val isSchedulerRegistration =
        SchedulerRegistrationMethodNames.contains(call.getNameAsString) &&
          call.getArguments.size() >= 2 &&
          isConfiguredSchedulerAccessor(call, accessors)
      val jobArgument = if isSchedulerRegistration then call.getArgument(1) else null
      val forbiddenJob =
        isSchedulerRegistration && (jobArgument match
          case _: LambdaExpr | _: MethodReferenceExpr => true
          case creation: ObjectCreationExpr           => creation.getAnonymousClassBody.isPresent
          case _                                      => false)
      Maybe
        .when(forbiddenJob)(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "scheduler-job-must-be-named-class",
            message =
              "scheduler job must be a named Job class (bind(...Job.class) or a pre-bound named Job variable); " +
                "lambda, method reference and anonymous class jobs are not accepted under the named-class policy " +
                "(the runtime synthetic-class check does not itself reject anonymous classes)",
            severity = Severity.Error
          )
        )
        .toChunk
    }

  val schedulerLambdaJobApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  private val SchedulerRegistrationMethodNames =
    Set("fixedRate", "dailyAt", "hourlyAt", "weeklyAt", "monthlyAt", "trigger")

  private def isConfiguredSchedulerAccessor(call: MethodCallExpr, accessors: Set[String]): Boolean =
    call.getScope.toMaybe match
      case Present(scope: MethodCallExpr) => accessors.contains(scope.getNameAsString)
      case _                              => false

  val scanNoBlankLineBetweenEnumConstants: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq.flatMap { enumDeclaration =>
      enumDeclaration.getEntries.asScala.toSeq.sliding(2).toSeq.flatMap {
        case Seq(previous, current) =>
          val previousEndLine = previous.getEnd.toMaybe.map(_.line)
          val currentBeginLine =
            Maybe
              .fromOption(current.getAnnotations.asScala.headOption)
              .flatMap(annotation => maybeFromOptional(annotation.getBegin))
              .map(_.line)
              .orElse(maybeFromOptional(current.getBegin).map(_.line))
          val hasBlankGap =
            previousEndLine.zip(currentBeginLine).exists((endLine, beginLine) => beginLine > endLine + 1)
          Maybe
            .when(hasBlankGap)(
              LintFinding(
                file = context.displayPath,
                line = currentBeginLine.getOrElse(lineOf(current)),
                rule = "no-blank-line-between-enum-constants",
                message =
                  s"enum constants must not be separated by blank lines; keep the constant list of '${enumDeclaration.getNameAsString}' compact with each annotation directly above its constant"
              )
            )
            .toChunk
        case _ => Nil
      }
    }

end NamingPlacementRules
