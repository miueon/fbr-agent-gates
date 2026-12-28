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
import com.github.javaparser.ast.stmt.{BlockStmt, ExpressionStmt, ReturnStmt, SwitchStmt}
import com.github.javaparser.ast.{CompilationUnit, Modifier, Node}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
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
    expectation: String
)

final case class TestSchemaMatch(
    lineNode: Node,
    testModuleName: String
)

final case class MapKeyDimension(words: Seq[String]):
  private def capitalize(word: String): String =
    if word.isEmpty then word
    else if word.forall(_.isUpper) then word
    else s"${word.head.toUpper}${word.tail}"

  def compactName: String =
    words.map(capitalize).mkString

  def displayName: String =
    compactName.headOption.map(head => s"${head.toLower}${compactName.tail}").getOrElse(compactName)

val mapKeyDimensionTokens =
  Set("id", "key", "code", "uuid", "guid", "name", "type", "status", "number", "no", "time", "date")

val accessorLikePrefixes = Seq("get", "find", "load", "list", "fetch", "select")

object NamingPlacementRules:
  val scanDeterministicSchemaStyle: RuleScan = (context, fileIndex, _) =>
    val hits = mutable.ArrayBuffer.empty[LintFinding]
    def report(node: Node, invariant: String): Unit =
      hits += LintFinding(context.displayPath, lineOf(node), "deterministic-schema-style", invariant)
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
        fields.foreach { field =>
          val temporal = isInstantField(field)
          if temporal then
            field.getVariables.asScala
              .filterNot(_.getNameAsString.endsWith("Time"))
              .foreach(variable => report(variable, "instant-bearing schema field must end with Time"))
            if fields.dropWhile(_ ne field).drop(1).exists(!isInstantField(_)) then
              report(field, "instant-bearing schema fields must form the final instance-field block")
          field.getAnnotations.asScala.foreach { annotation =>
            val property   = frameworkAnnotation(annotation, "core.framework.api.json.Property")
            val mongoField = frameworkAnnotation(annotation, "core.framework.mongo.Field")
            val column     = frameworkAnnotation(annotation, "core.framework.db.Column")
            if property || mongoField || column then
              annotationStringValue(annotation).foreach { name =>
                if property && !snake(name) then report(annotation, "DTO @Property name must be snake_case")
                if (mongoField || column) && !snake(name) then
                  report(annotation, "@Field/@Column name must be snake_case")
                if temporal && !name.endsWith("_time") then
                  report(annotation, "instant-bearing serialized field name must end with _time")
              }
          }
        }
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
    val typeFindings = fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceType]).asScala.toSeq.collect {
      case classOrInterfaceType
          if classOrInterfaceType.getScope.isPresent &&
            !isMethodReferenceScopeType(classOrInterfaceType) &&
            looksLikeFullyQualifiedTypeOwnerText(classOrInterfaceType.getNameWithScope) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(classOrInterfaceType),
          rule = "no-fully-qualified-names-in-code",
          message = s"use imports instead of fully-qualified type '${classOrInterfaceType.getNameWithScope}'"
        )
    }

    val methodOwnerFindings = fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
      case methodCallExpr
          if methodCallExpr.getScope.toMaybe.exists(scope => looksLikeFullyQualifiedTypeOwnerText(scope.toString)) =>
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
        case methodReferenceExpr if looksLikeFullyQualifiedTypeOwnerText(methodReferenceExpr.getScope.toString) =>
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
              .flatMap(variable => containerNamingMatch(variable, "private field"))
          }
          .getOrElse(Nil)
      }

    val localVariableMatches =
      fileIndex.compilationUnit.findAll(classOf[VariableDeclarationExpr]).asScala.toSeq.flatMap {
        variableDeclarationExpr =>
          variableDeclarationExpr.getVariables.asScala.toSeq
            .flatMap(variable => containerNamingMatch(variable, "local variable"))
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
            containerNamingMatchForParameter(parameter, "parameter")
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
                      s"managed core-ng owner '$name' under a service package is proven managed by @Inject/bind evidence but does not end with 'Service'; under service/** the Service postfix is the ownership signal separating managed application objects from static namespaces"
                  )
                )
              case ServiceTopologyRules.OwnerShape.StaticNamespace if name.endsWith("Service") =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package ends with 'Service'; the Service postfix is reserved for managed core-ng application objects, so the name misstates its ownership - rename with an approved semantic postfix (e.g. Parser, Converter, Helper)"
                  )
                )
              case ServiceTopologyRules.OwnerShape.StaticNamespace if !hasApprovedNamespacePostfix(name) =>
                Seq(
                  LintFinding(
                    file = context.displayPath,
                    line = lineOf(classDecl),
                    rule = "service-owner-naming-grammar",
                    message =
                      s"static-only namespace '$name' under a service package lacks an approved semantic postfix; approved vocabulary: ${approvedStaticNamespacePostfixes.toSeq.sorted.mkString(", ")}"
                  )
                )
              case _ => Nil
          end if
        }

  val serviceOwnerNamingGrammarApplicable: JavaLintContext => Boolean = context =>
    isPlacementGatePath(context.displayPath)

  val scanBuilderConverterClassShape: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { classDeclaration =>
      val className   = classDeclaration.getNameAsString
      val isBuilder   = className.endsWith("Builder")
      val isConverter = className.endsWith("Converter")
      Maybe
        .when(
          !classDeclaration.isInterface && !classDeclaration.isAbstract && (isBuilder || isConverter)
        ) {
          val instanceFields = classDeclaration.getFields.asScala.toSeq.filterNot(_.isStatic)
          val instanceMethods =
            classDeclaration.getMethods.asScala.toSeq.filterNot(_.isStatic)
          val hasInjectedField =
            classDeclaration.getFields.asScala.toSeq.exists(field => hasAnnotation(field, "Inject"))
          if isBuilder && instanceFields.isEmpty && instanceMethods.isEmpty then
            Present(
              LintFinding(
                file = context.displayPath,
                line = lineOf(classDeclaration),
                rule = "builder-converter-shape-mismatch",
                message =
                  s"'*Builder' class '$className' holds no instance state and declares no instance methods; a Builder is stateful instance construction (a static factory entry point such as 'static builder()' is allowed only alongside instance state). Rename stateless static work to '*Converter'"
              )
            )
          else if isConverter && (instanceFields.nonEmpty || instanceMethods.nonEmpty || hasInjectedField) then
            Present(
              LintFinding(
                file = context.displayPath,
                line = lineOf(classDeclaration),
                rule = "builder-converter-shape-mismatch",
                message =
                  s"'*Converter' class '$className' carries instance state, instance methods or injected state; a Converter is stateless static pure transformation without DI. Rename stateful instance work to '*Builder'"
              )
            )
          else Absent
          end if
        }
        .flatten
        .toChunk
    }

  val builderConverterClassShapeApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoRedundantEnumNameAccessor: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[EnumDeclaration]).asScala.toSeq.flatMap { enumDeclaration =>
      Maybe
        .when(enumDeclaration.getImplementedTypes.isEmpty) {
          enumDeclaration.getMethods.asScala.toSeq.flatMap { methodDeclaration =>
            Maybe
              .when(
                Set("value", "code").contains(methodDeclaration.getNameAsString) &&
                  methodDeclaration.getParameters.isEmpty &&
                  rawTypeText(methodDeclaration.getType.asString) == "String" &&
                  returnsNameCall(methodDeclaration)
              ) {
                LintFinding(
                  file = context.displayPath,
                  line = lineOf(methodDeclaration),
                  rule = "no-redundant-enum-name-accessor",
                  message =
                    s"enum accessor '${methodDeclaration.getNameAsString}()' in '${enumDeclaration.getNameAsString}' only returns 'name()'; delete the redundant alias and use the framework enum codec / 'name()' (an accessor required by an implemented interface contract is allowed)"
                )
              }
              .toChunk
          }
        }
        .getOrElse(Nil)
    }

  val noRedundantEnumNameAccessorApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanInjectFieldNameFromType: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.toSeq.flatMap { owner =>
      val entries = owner.getFields.asScala.toSeq
        .filter(field => !field.isStatic && hasAnnotation(field, "Inject"))
        .flatMap { field =>
          field.getVariables.asScala.toSeq
            .map(variable => (field, variable.getNameAsString, expectedInjectFieldName(field.getElementType)))
        }
      val countsByExpected = entries.groupMap(_._3)(_._2).view.mapValues(_.size).toMap
      entries.flatMap { case (field, variableName, expectedName) =>
        val capitalizedExpected =
          expectedName.headOption.map(head => s"${head.toUpper}${expectedName.tail}").getOrElse(expectedName)
        val isDistinctInstanceName = countsByExpected.getOrElse(expectedName, 0) >= 2 &&
          (variableName.endsWith(capitalizedExpected) ||
            (variableName.startsWith(expectedName) && variableName.length > expectedName.length))
        Maybe
          .when(variableName != expectedName && !isDistinctInstanceName) {
            LintFinding(
              file = context.displayPath,
              line = lineOf(field),
              rule = "inject-field-name-from-type",
              message =
                s"@Inject field '$variableName' in '${owner.getNameAsString}' does not derive from its full type name; expected '$expectedName' (meaningful qualified names are allowed only to distinguish distinct instances of the same type)"
            )
          }
          .toChunk
      }
    }

  val injectFieldNameFromTypeApplicable: JavaLintContext => Boolean = context =>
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

  private def isPluralLikeName(name: String): Boolean =
    val normalizedName = name.toLowerCase
    normalizedName.endsWith("s") || irregularPluralNames.contains(normalizedName)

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

  private def containerNamingKind(typeDescription: String): Maybe[ContainerNamingKind] =
    rawTypeName(typeDescription) match
      case rawType if rawType.endsWith("Optional") => Present(ContainerNamingKind.Optional)
      case rawType if rawType.endsWith("Map")      => Present(ContainerNamingKind.Map)
      case rawType if rawType.endsWith("List") || rawType.endsWith("Set") || rawType.endsWith("Collection") =>
        Present(ContainerNamingKind.Collection)
      case _ =>
        Absent

  private def normalizedCamelWords(value: String): Seq[String] =
    camelWords(value).map(word =>
      if word.isEmpty then word
      else if word.forall(_.isUpper) then word
      else s"${word.head.toUpper}${word.tail}"
    )

  private def stripKnownAccessorPrefix(name: String): String =
    Maybe.fromOption(
      accessorLikePrefixes.find(prefix =>
        name.startsWith(prefix) && name.length > prefix.length && name(prefix.length).isUpper
      )
    ) match
      case Present(prefix) => name.drop(prefix.length)
      case Absent          => name

  private def mapNameCoreWords(name: String): Seq[String] =
    normalizedCamelWords(name.stripSuffix("Map"))

  private def hasByKeyDimension(words: Seq[String]): Boolean =
    words.indexWhere(_.equalsIgnoreCase("By")) match
      case index if index >= 0 && index < words.size - 1 => true
      case _                                             => false

  private def hasExplicitMapKeyDimensionShape(name: String): Boolean =
    val words = mapNameCoreWords(name)
    hasByKeyDimension(words) || words.exists(word => mapKeyDimensionTokens.contains(word.toLowerCase))

  private def inferredMapKeyDimension(variable: VariableDeclarator): Maybe[MapKeyDimension] =
    variable.getInitializer.toMaybe.flatMap(inferMapKeyDimensionFromExpression)

  private def inferMapKeyDimensionFromExpression(expression: Expression): Maybe[MapKeyDimension] =
    unwrapExpression(expression) match
      case methodCall: MethodCallExpr =>
        inferMapKeyDimensionFromMethodName(methodCall.getNameAsString)
          .orElse(inferMapKeyDimensionFromCollectCall(methodCall))
      case _ =>
        Absent

  private def inferMapKeyDimensionFromMethodName(methodName: String): Maybe[MapKeyDimension] =
    val words = normalizedCamelWords(stripKnownAccessorPrefix(methodName))
    val wordsWithoutMap =
      if words.lastOption.contains("Map") then words.dropRight(1)
      else words

    wordsWithoutMap.indexWhere(_.equalsIgnoreCase("By")) match
      case index if index >= 0 && index < wordsWithoutMap.size - 1 =>
        Present(MapKeyDimension(wordsWithoutMap.drop(index + 1)))
      case _ =>
        val explicitIndex = wordsWithoutMap.lastIndexWhere(word => mapKeyDimensionTokens.contains(word.toLowerCase))
        Maybe.when(explicitIndex >= 0) {
          val startIndex = math.max(0, explicitIndex - 1)
          MapKeyDimension(wordsWithoutMap.slice(startIndex, explicitIndex + 1))
        }

  private def inferMapKeyDimensionFromCollectCall(collectCall: MethodCallExpr): Maybe[MapKeyDimension] =
    Maybe
      .when(collectCall.getNameAsString == "collect" && collectCall.getArguments.size() == 1) {
        unwrapExpression(collectCall.getArgument(0))
      }
      .collect {
        case collectorFactory: MethodCallExpr if isCollectorsMapFactoryCall(collectorFactory) => collectorFactory
      }
      .flatMap(collectorFactory =>
        Maybe
          .when(collectorFactory.getArguments.size() >= 1)(collectorFactory.getArgument(0))
          .flatMap(inferMapKeyDimensionFromKeyExtractor)
      )

  private def isCollectorsMapFactoryCall(methodCall: MethodCallExpr): Boolean =
    Set("toMap", "groupingBy").contains(methodCall.getNameAsString) &&
      methodCall.getScope.toMaybe.exists(scope =>
        scope.toString == "Collectors" || scope.toString.endsWith(".Collectors")
      )

  private def inferMapKeyDimensionFromKeyExtractor(expression: Expression): Maybe[MapKeyDimension] =
    unwrapExpression(expression) match
      case lambdaExpr: LambdaExpr =>
        lambdaReturnExpression(lambdaExpr).flatMap(inferMapKeyDimensionFromKeyExtractor)
      case methodReferenceExpr: MethodReferenceExpr =>
        inferMapKeyDimensionFromMemberName(methodReferenceExpr.getIdentifier)
      case fieldAccessExpr: FieldAccessExpr =>
        inferMapKeyDimensionFromMemberName(fieldAccessExpr.getNameAsString)
      case methodCallExpr: MethodCallExpr =>
        inferMapKeyDimensionFromMemberName(methodCallExpr.getNameAsString)
      case nameExpr: NameExpr =>
        inferMapKeyDimensionFromMemberName(nameExpr.getNameAsString)
      case _ =>
        Absent

  private def lambdaReturnExpression(lambdaExpr: LambdaExpr): Maybe[Expression] =
    lambdaExpr.getBody match
      case expressionStmt: ExpressionStmt =>
        Present(expressionStmt.getExpression)
      case blockStmt: BlockStmt =>
        blockStmt.getStatements.asScala.toSeq match
          case Seq(returnStmt: ReturnStmt) => returnStmt.getExpression.toMaybe
          case _                           => Absent
      case _ =>
        Absent

  private def inferMapKeyDimensionFromMemberName(memberName: String): Maybe[MapKeyDimension] =
    val words = normalizedCamelWords(stripKnownAccessorPrefix(memberName))
    Maybe.when(words.nonEmpty && words.exists(word => mapKeyDimensionTokens.contains(word.toLowerCase))) {
      MapKeyDimension(words)
    }

  private def variableNameContainsMapKeyDimension(variableName: String, keyDimension: MapKeyDimension): Boolean =
    val normalizedName   = variableName.stripSuffix("Map").toLowerCase
    val compactDimension = keyDimension.compactName.toLowerCase
    normalizedName.contains(compactDimension) || normalizedName.contains(s"by$compactDimension")

  private def suggestedMapVariableName(variableName: String, keyDimensionOpt: Maybe[MapKeyDimension]): Maybe[String] =
    val hasMapSuffix     = variableName.endsWith("Map")
    val inferredFromName = hasExplicitMapKeyDimensionShape(variableName)
    keyDimensionOpt match
      case Present(keyDimension) if !variableNameContainsMapKeyDimension(variableName, keyDimension) =>
        val baseName         = variableName.stripSuffix("Map")
        val explicitBaseName = if inferredFromName then baseName else s"$baseName${keyDimension.compactName}"
        Present(s"${explicitBaseName}Map")
      case Absent if !hasMapSuffix =>
        Present(s"${variableName}Map")
      case _ =>
        Absent

  private def mapNamingExpectation(variableName: String, keyDimensionOpt: Maybe[MapKeyDimension]): String =
    val missingMapSuffix = !variableName.endsWith("Map")
    val missingKeyDimension = !hasExplicitMapKeyDimensionShape(variableName) ||
      keyDimensionOpt.exists(keyDimension => !variableNameContainsMapKeyDimension(variableName, keyDimension))
    val guidance = suggestedMapVariableName(variableName, keyDimensionOpt)
      .map(suggestedName => s"; prefer '$suggestedName'-style naming")
      .getOrElse("")
    val dimensionDetail = keyDimensionOpt
      .filter(keyDimension => !variableNameContainsMapKeyDimension(variableName, keyDimension))
      .map(keyDimension => s" for the ${keyDimension.displayName} lookup")
      .getOrElse("")

    (missingMapSuffix, missingKeyDimension) match
      case (true, true) =>
        s"rename with a Map suffix and explicit lookup dimension$dimensionDetail$guidance"
      case (true, false) =>
        s"rename with a Map suffix$guidance"
      case (false, true) =>
        s"rename with an explicit lookup dimension$dimensionDetail$guidance"
      case (false, false) =>
        "rename with a Map suffix and explicit lookup dimension"
  end mapNamingExpectation

  private def resolvedTypeDescription(variable: VariableDeclarator): Maybe[String] =
    Result
      .catching[Throwable](variable.getType.resolve())
      .toMaybe
      .map(resolvedType => Result.catching[Throwable](resolvedType.describe()).toMaybe.getOrElse(resolvedType.toString))

  private def containerNamingMatch(variable: VariableDeclarator, ownerLabel: String): Maybe[ContainerNamingMatch] =
    val variableName = variable.getNameAsString

    Maybe
      .when(!isAllCapsConstant(variableName)) {
        resolvedTypeDescription(variable)
          .flatMap(typeDescription =>
            containerNamingKind(typeDescription).flatMap { kind =>
              kind match
                case ContainerNamingKind.Optional =>
                  Maybe.when(!variableName.endsWith("Opt")) {
                    ContainerNamingMatch(
                      variable,
                      variableName,
                      typeDescription,
                      kind,
                      ownerLabel,
                      "rename with an Opt suffix"
                    )
                  }
                case ContainerNamingKind.Map =>
                  val keyDimensionOpt = inferredMapKeyDimension(variable)
                  val conforms = variableName.endsWith("Map") &&
                    hasExplicitMapKeyDimensionShape(variableName) &&
                    keyDimensionOpt
                      .forall(keyDimension => variableNameContainsMapKeyDimension(variableName, keyDimension))

                  Maybe.when(!conforms) {
                    ContainerNamingMatch(
                      variable,
                      variableName,
                      typeDescription,
                      kind,
                      ownerLabel,
                      mapNamingExpectation(variableName, keyDimensionOpt)
                    )
                  }
                case ContainerNamingKind.Collection =>
                  Maybe.when(!isPluralLikeName(variableName)) {
                    ContainerNamingMatch(
                      variable,
                      variableName,
                      typeDescription,
                      kind,
                      ownerLabel,
                      "rename to a plural-like collection name"
                    )
                  }
            }
          )
      }
      .flatten
  end containerNamingMatch

  private def containerNamingMatchForParameter(
      parameter: Parameter,
      ownerLabel: String
  ): Maybe[ContainerNamingMatch] =
    val variableName = parameter.getNameAsString

    Maybe
      .when(!isAllCapsConstant(variableName)) {
        val typeDescription = Result
          .catching[Throwable](parameter.getType.resolve())
          .toMaybe
          .map(resolvedType =>
            Result.catching[Throwable](resolvedType.describe()).toMaybe.getOrElse(resolvedType.toString)
          )
          .getOrElse(parameter.getType.asString)
        containerNamingKind(typeDescription).flatMap { kind =>
          kind match
            case ContainerNamingKind.Optional =>
              Maybe.when(!variableName.endsWith("Opt")) {
                ContainerNamingMatch(
                  parameter,
                  variableName,
                  typeDescription,
                  kind,
                  ownerLabel,
                  "rename with an Opt suffix"
                )
              }
            case ContainerNamingKind.Map =>
              val conforms = variableName.endsWith("Map") && hasExplicitMapKeyDimensionShape(variableName)
              Maybe.when(!conforms) {
                ContainerNamingMatch(
                  parameter,
                  variableName,
                  typeDescription,
                  kind,
                  ownerLabel,
                  mapNamingExpectation(variableName, Absent)
                )
              }
            case ContainerNamingKind.Collection =>
              Maybe.when(!isPluralLikeName(variableName)) {
                ContainerNamingMatch(
                  parameter,
                  variableName,
                  typeDescription,
                  kind,
                  ownerLabel,
                  "rename to a plural-like collection name"
                )
              }
        }
      }
      .flatten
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

  private def lowerCamelAcronymFold(name: String): String =
    if name.isEmpty then name
    else
      val firstLowerIndex = name.indexWhere(_.isLower)
      if firstLowerIndex < 0 then name.toLowerCase
      else if firstLowerIndex <= 1 then s"${name.head.toLower}${name.tail}"
      else
        val acronymRun = name.take(firstLowerIndex)
        s"${acronymRun.dropRight(1).toLowerCase}${name.drop(firstLowerIndex - 1)}"

  private def expectedInjectFieldName(fieldType: Type): String =
    fieldType match
      case classType: ClassOrInterfaceType =>
        val rawName  = rawTypeText(classType.asString)
        val typeArgs = classType.getTypeArguments.toMaybe.map(_.asScala.toSeq).getOrElse(Nil)
        val isIndexedCollection =
          (rawName == "MongoCollection" || rawName == "Repository" || rawName.endsWith("Collection")) &&
            typeArgs.sizeIs == 1
        if isIndexedCollection then
          val suffix = if rawName == "MongoCollection" then "Collection" else rawName
          s"${lowerCamelAcronymFold(rawTypeText(typeArgs.head.asString))}$suffix"
        else lowerCamelAcronymFold(rawName)
      case other => lowerCamelAcronymFold(rawTypeText(other.asString))

  private def containerNamingFinding(context: JavaLintContext, matchResult: ContainerNamingMatch): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(matchResult.lineNode),
      rule = "container-type-postfix-naming",
      message =
        s"${matchResult.ownerLabel} '${matchResult.variableName}' has type '${matchResult.typeDescription}'; ${matchResult.expectation}"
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
    "Utils"
  )

  private def hasApprovedNamespacePostfix(name: String): Boolean =
    approvedStaticNamespacePostfixes.exists(name.endsWith)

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

  val scanNoThreadSleepInTests: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val isThreadSleep =
        call.getNameAsString == "sleep" &&
          call.getScope.toMaybe.exists(_.toString == "Thread")
      Maybe
        .when(isThreadSleep && !isRaceWindowSleep(call))(
          LintFinding(
            file = context.displayPath,
            line = lineOf(call),
            rule = "no-thread-sleep-in-tests",
            message =
              "Thread.sleep in a test synchronizes on wall-clock time and flakes; await a latch/condition with a timeout, or drive time via an injected clock. A deliberate race-window reproduction keeps the sleep off the assertion precondition path",
            severity = Severity.Warning
          )
        )
        .toChunk
    }

  val noThreadSleepInTestsApplicable: JavaLintContext => Boolean = context => isTestJavaPath(context.displayPath)

  private def isRaceWindowSleep(call: MethodCallExpr): Boolean =
    call
      .findAncestor(classOf[com.github.javaparser.ast.body.MethodDeclaration])
      .toMaybe
      .exists(_.getNameAsString.toLowerCase.contains("race"))

  val scanSchedulerLambdaJob: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val isSchedulerRegistration =
        SchedulerRegistrationMethodNames.contains(call.getNameAsString) &&
          call.getArguments.size() >= 2 &&
          isSchedulerReceiver(call)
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
              "scheduler job must be a named Job class bound via bind(...Job.class); a lambda, method reference or anonymous class is rejected at boot by SchedulerConfig.validateJob",
            severity = Severity.Warning
          )
        )
        .toChunk
    }

  val schedulerLambdaJobApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  private val SchedulerRegistrationMethodNames =
    Set("fixedRate", "dailyAt", "hourlyAt", "weeklyAt", "monthlyAt", "trigger")

  private def isSchedulerReceiver(call: MethodCallExpr): Boolean =
    val scopeText = call.getScope.toMaybe.map(_.toString).getOrElse("")
    scopeText == "schedule()" || scopeText.endsWith("schedule()") || scopeText.contains("Scheduler") ||
    scopeText.endsWith("Scheduler") || scopeText.contains("schedule")

  val scanTestModuleSchemaInitialization: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit
      .findAll(classOf[ClassOrInterfaceDeclaration])
      .asScala
      .toSeq
      .flatMap { typeDecl =>
        if !typeDecl.getNameAsString.endsWith("TestModule") then Nil
        else
          typeDecl.getMethods.asScala.toSeq.flatMap { method =>
            testModuleSchemaMatch(typeDecl, method).map { matchResult =>
              LintFinding(
                file = context.displayPath,
                line = lineOf(matchResult.lineNode),
                rule = "test-module-schema-initialization",
                message =
                  s"DB-backed test module '${matchResult.testModuleName}' uses initDB() without initDB().createSchema(); add initDB().createSchema() after load(...) so Flyway/HSQLDB creates tables - non-DB test modules do not need it",
                severity = Severity.Warning
              )
            }.toChunk
          }
      }

  val testModuleSchemaApplicable: JavaLintContext => Boolean = context => isTestJavaPath(context.displayPath)

  private def testModuleSchemaMatch(
      typeDecl: ClassOrInterfaceDeclaration,
      method: com.github.javaparser.ast.body.MethodDeclaration
  ): Maybe[TestSchemaMatch] =
    if method.getNameAsString != "initialize" then Absent
    else
      methodBody(method) match
        case Present(body) =>
          val calls     = body.findAll(classOf[MethodCallExpr]).asScala.toSeq
          val hasInitDb = calls.exists(_.getNameAsString == "initDB")
          val hasSchema = calls.exists(call => call.getNameAsString == "createSchema")
          val hasLoad   = calls.exists(_.getNameAsString == "load")
          val dbBacked  = hasLoad && hasInitDb
          val dbEvident = hasInitDb && !hasSchema && dbBacked
          Maybe.when(dbEvident)(TestSchemaMatch(method, typeDecl.getNameAsString))
        case Absent => Absent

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
