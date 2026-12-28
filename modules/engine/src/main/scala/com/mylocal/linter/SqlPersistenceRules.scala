package com.mylocal.linter
import com.github.javaparser.JavaParser
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.`type`.ClassOrInterfaceType
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, MethodDeclaration, VariableDeclarator}
import com.github.javaparser.ast.expr.{
  AnnotationExpr,
  BinaryExpr,
  BooleanLiteralExpr,
  CastExpr,
  ClassExpr,
  ConditionalExpr,
  Expression,
  FieldAccessExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  MethodReferenceExpr,
  NameExpr,
  NormalAnnotationExpr,
  NullLiteralExpr,
  ObjectCreationExpr,
  TypeExpr
}
import com.github.javaparser.ast.stmt.{DoStmt, ForEachStmt, ForStmt, TryStmt, WhileStmt}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

final case class SqlStringAnalysis(
    textFragments: Seq[String] = Nil,
    hasQuotedValuePlaceholderText: Boolean = false,
    hasTableNameReflection: Boolean = false,
    hasEmbeddedValueExpression: Boolean = false
):
  def combine(other: SqlStringAnalysis): SqlStringAnalysis =
    SqlStringAnalysis(
      textFragments = textFragments ++ other.textFragments,
      hasQuotedValuePlaceholderText = hasQuotedValuePlaceholderText || other.hasQuotedValuePlaceholderText,
      hasTableNameReflection = hasTableNameReflection || other.hasTableNameReflection,
      hasEmbeddedValueExpression = hasEmbeddedValueExpression || other.hasEmbeddedValueExpression
    )

  def sqlText: String = textFragments.mkString

object SqlStringAnalysis:
  val empty = SqlStringAnalysis()

final case class MethodSqlContext(
    localVariableInitializers: Map[String, Seq[(Int, Expression)]],
    stringBuilderInitializers: Map[String, (Int, Maybe[Expression])],
    stringBuilderAppends: Map[String, Seq[(Int, Expression)]]
)

final case class SqlCallExtraction(
    call: MethodCallExpr,
    sqlAnalysis: SqlStringAnalysis
)

object SqlPersistenceRules:
  val scanSqlNoWildcardSelect: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
      case sqlCallExtraction if containsWildcardSelect(sqlCallExtraction.sqlAnalysis.sqlText) =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-no-wildcard-select",
          "SQL in Database/Repository call uses SELECT *; prefer an explicit projection"
        )
    }

  val sqlNoWildcardSelectApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSqlNoSingleQuoteSql: RuleScan = (context, fileIndex, _) =>
    val sqlCallFindings = fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
      case sqlCallExtraction if containsSingleQuote(sqlCallExtraction.sqlAnalysis.sqlText) =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-no-single-quote-sql",
          "SQL in Database/Repository call contains single quotes; prefer placeholders or typed DB params instead of quoted literals"
        )
    }

    val sqlConstructionFindings = fileIndex.methodDeclarations.flatMap(sqlConstructionAnalyses).collect {
      case (lineNode, sqlAnalysis) if containsSingleQuote(sqlAnalysis.sqlText) =>
        sqlConstructionFinding(
          context,
          lineNode,
          "sql-no-single-quote-sql",
          "SQL in Java-owned SQL construction contains single quotes; prefer placeholders or typed DB params instead of quoted literals"
        )
    }

    (sqlCallFindings ++ sqlConstructionFindings)
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val sqlNoSingleQuoteSqlApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSqlPreferDbStringUtilPlaceholderText: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
      case sqlCallExtraction
          if sqlCallExtraction.sqlAnalysis.hasQuotedValuePlaceholderText ||
            sqlCallExtraction.sqlAnalysis.hasEmbeddedValueExpression =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-prefer-dbstringutil-placeholder-text",
          "SQL embeds bind values instead of placeholders; bind values as ? params (DBStringUtil.placeHolderText(values) for IN lists) and keep only structure fragments inline"
        )
    }

  val sqlPreferDbStringUtilPlaceholderTextApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSqlPreferRepositoryPartialUpdate: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
      case sqlCallExtraction
          if isDatabaseExecuteCall(sqlCallExtraction.call) &&
            isSimpleRepositoryPartialUpdateCandidate(sqlCallExtraction.sqlAnalysis.sqlText) =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-prefer-repository-partial-update",
          "simple repo-backed partial update uses database.execute(\"UPDATE ...\"); prefer Repository.partialUpdate(...) for readability and field-write traceability"
        )
    }

  val sqlPreferRepositoryPartialUpdateApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSqlPreferDbStringUtilTableName: RuleScan = (context, fileIndex, _) =>
    val sqlFormatFindings = fileIndex.methodDeclarations.flatMap { method =>
      val methodContext = methodSqlContext(method)
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
          case methodCallExpr
              if isStringsFormatCall(methodCallExpr) &&
                looksLikeSql(
                  sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr)).sqlText
                ) &&
                methodCallExpr.getArguments.asScala.toSeq
                  .drop(1)
                  .exists(argument =>
                    sqlStringAnalysis(argument, methodContext, lineOf(methodCallExpr)).hasTableNameReflection
                  ) =>
            sqlConstructionFinding(
              context,
              methodCallExpr,
              "sql-prefer-dbstringutil-table-name",
              "SQL construction uses Entity.class.getAnnotation(Table.class).name(); prefer DBStringUtil.tableName(Entity.class)"
            )
        }
      }
    }

    val sqlCallFindings = fileIndex.methodDeclarations.flatMap(sqlCallExtractions).collect {
      case sqlCallExtraction if sqlCallExtraction.sqlAnalysis.hasTableNameReflection =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-prefer-dbstringutil-table-name",
          "SQL construction uses Entity.class.getAnnotation(Table.class).name(); prefer DBStringUtil.tableName(Entity.class)"
        )
    }

    (sqlFormatFindings ++ sqlCallFindings)
      .groupBy(finding => (finding.line, finding.message))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(finding => (finding.line, finding.message))

  val sqlPreferDbStringUtilTableNameApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoSingleDocWriteInLoop: RuleScan = (context, fileIndex, _) =>
    val effectBoundaryNames = effectBoundaryFieldNames(fileIndex)
    singleDocWriteLoopSites(fileIndex)
      .filter(site => isHighConfidenceBatchSite(site, effectBoundaryNames) && site.writeKind.isStrictBatchKind)
      .map(site => batchWriteFinding(context, site, "no-single-doc-write-in-loop", strictBatchWriteMessage(site)))

  val noSingleDocWriteInLoopApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSingleDocWriteInLoopCandidate: RuleScan = (context, fileIndex, _) =>
    val effectBoundaryNames = effectBoundaryFieldNames(fileIndex)
    singleDocWriteLoopSites(fileIndex)
      .filterNot(site => isHighConfidenceBatchSite(site, effectBoundaryNames) && site.writeKind.isStrictBatchKind)
      .map { site =>
        batchWriteFinding(
          context,
          site,
          "single-doc-write-in-loop-candidate",
          candidateBatchWriteMessage(site),
          severity = Severity.Warning
        )
      }

  val singleDocWriteInLoopCandidateApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSqlMultiTableViaRepository: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      val methodContext = methodSqlContext(method)
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
          case call
              if Set("select", "selectOne", "count").contains(call.getNameAsString) &&
                call.getArguments.size() >= 1 &&
                directReceiverName(call).exists(_.endsWith("Repository")) &&
                isMultiTableSql(sqlStringAnalysis(call.getArgument(0), methodContext, lineOf(call)).sqlText) =>
            sqlConstructionFinding(
              context,
              call,
              "sql-multi-table-via-repository",
              "multi-table SQL is passed to a Repository; route joins/multi-table SQL through Database.select(sql, View.class, params)"
            )
        }
      }
    }

  val sqlMultiTableViaRepositoryApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoNullSkipLimit: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
          case call
              if Set("skip", "limit").contains(call.getNameAsString) &&
                call.getArguments.size() == 1 &&
                unwrapExpression(call.getArgument(0)).isInstanceOf[NullLiteralExpr] =>
            sqlConstructionFinding(
              context,
              call,
              "no-null-skip-limit",
              s"${call.getNameAsString}(null) resets pagination silently; guard with a null check instead of passing null"
            )
        }
      }
    }

  val noNullSkipLimitApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoMaxValueBatchLimit: RuleScan = (context, fileIndex, _) =>
    val callFindings = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
          case call
              if Set("limit", "skip", "batchSize", "size").contains(call.getNameAsString) &&
                call.getArguments.asScala.exists(isIntegerMaxValueAccess) =>
            sqlConstructionFinding(
              context,
              call,
              "no-max-value-batch-limit",
              "Integer.MAX_VALUE must not be used as a batch/page limit; use an explicit batch size constant"
            )
        }
      }
    }
    val declaratorFindings =
      (fileIndex.fieldDeclarations.flatMap(_.getVariables.asScala.toSeq) ++
        fileIndex.methodDeclarations.flatMap(_.findAll(classOf[VariableDeclarator]).asScala.toSeq)).collect {
        case declarator
            if declarator.getNameAsString.matches("(?i).*(BATCH|LIMIT|PAGE).*") &&
              declarator.getInitializer.toMaybe.exists(isIntegerMaxValueAccess) =>
          sqlConstructionFinding(
            context,
            declarator,
            "no-max-value-batch-limit",
            s"'${declarator.getNameAsString}' is initialized with Integer.MAX_VALUE as a batch/page limit; use an explicit batch size constant"
          )
      }
    callFindings ++ declaratorFindings

  val noMaxValueBatchLimitApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanNoServiceRepositoryReachThrough: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.collect {
          case call if isServiceReachThrough(call) =>
            sqlConstructionFinding(
              context,
              call,
              "no-service-repository-reach-through",
              "service reach-through to a repository/collection storage member; inject the repository/collection directly instead of chaining through a service"
            )
        }
      }
    }

  val noServiceRepositoryReachThroughApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanProjectionViewNotRegistered: RuleScan = (context, fileIndex, _) =>
    val candidates = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
          if Set("select", "selectOne").contains(call.getNameAsString) && call.getArguments.size() >= 2 &&
            directReceiverName(call).exists(receiver => receiver == "database" || receiver.endsWith("Database"))
          then projectionViewName(call).map(viewName => (call, viewName)).toChunk
          else Nil
        }
      }
    }
    if candidates.isEmpty then Nil
    else
      val facts = persistenceRepoFacts(context.root)
      val scope = scopeKeyOf(context.absolutePath)
      candidates.collect {
        case (call, viewName)
            if facts.projectionClassesByScope.getOrElse(scope, Set.empty).contains(viewName) &&
              !facts.registeredViewsByScope.getOrElse(scope, Set.empty).contains(viewName) =>
          sqlConstructionFinding(
            context,
            call,
            "projection-view-not-registered",
            s"projection '$viewName' is used as a Database.select result class but is not registered via db().view($viewName.class) in the module App bootstrap"
          )
      }
    end if

  val projectionViewNotRegisteredApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanUpsertOnAutoIncrementEntity: RuleScan = (context, fileIndex, _) =>
    val candidates = fileIndex.methodDeclarations.flatMap { method =>
      methodBody(method).toChunk.flatMap { body =>
        body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
          if call.getNameAsString == "upsert" && call.getArguments.size() >= 1 &&
            storageReceiverName(call).exists(_.endsWith("Repository"))
          then entityTypeName(call.getArgument(0), method).map(entityName => (call, entityName)).toChunk
          else Nil
        }
      }
    }
    if candidates.isEmpty then Nil
    else
      val facts = persistenceRepoFacts(context.root)
      candidates.collect {
        case (call, entityName) if facts.primaryKeyAutoIncrementByName.get(entityName).contains(Set(true)) =>
          sqlConstructionFinding(
            context,
            call,
            "upsert-on-auto-increment-entity",
            s"upsert on '$entityName' whose @PrimaryKey has autoIncrement = true is invalid; use insertIgnore or partialUpdate for auto-increment entities"
          )
      }
    end if

  val upsertOnAutoIncrementEntityApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  private def isMultiTableSql(sqlText: String): Boolean =
    val normalized = normalizedSql(sqlText)
    normalized.matches("(?i).*\\bJOIN\\b.*") ||
    normalized.matches(
      "(?i).*\\bFROM\\s+`?[A-Za-z0-9_]+`?(?:\\s+(?:AS\\s+)?`?[A-Za-z0-9_]+`?)?\\s*,\\s*`?[A-Za-z0-9_]+`?.*"
    )

  private def isIntegerMaxValueAccess(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case fieldAccess: FieldAccessExpr =>
        fieldAccess.getNameAsString == "MAX_VALUE" &&
        Set("Integer", "java.lang.Integer").contains(fieldAccess.getScope.toString)
      case _ => false

  private def receiverChainSegments(expression: Expression): Seq[String] =
    unwrapExpression(expression) match
      case fieldAccess: FieldAccessExpr =>
        receiverChainSegments(fieldAccess.getScope) :+ fieldAccess.getNameAsString
      case methodCall: MethodCallExpr =>
        maybeFromOptional(methodCall.getScope).map(receiverChainSegments).getOrElse(Seq.empty) :+
          methodCall.getNameAsString
      case nameExpr: NameExpr => Seq(nameExpr.getNameAsString)
      case _                  => Seq.empty

  private def isStorageSegment(segment: String): Boolean =
    segment.endsWith("Repository") || segment.endsWith("Collection") ||
      segment.matches("get[A-Za-z0-9_]*(Repository|Collection)")

  private def isServiceReachThrough(call: MethodCallExpr): Boolean =
    maybeFromOptional(call.getScope).map(receiverChainSegments).exists { segments =>
      segments.size >= 2 && segments.dropRight(1).exists(_.endsWith("Service")) && isStorageSegment(segments.last)
    }

  private final case class PersistenceRepoFacts(
      registeredViewsByScope: Map[String, Set[String]],
      projectionClassesByScope: Map[String, Set[String]],
      primaryKeyAutoIncrementByName: Map[String, Set[Boolean]]
  )

  private val persistenceFactsCache = mutable.Map.empty[Path, PersistenceRepoFacts]

  private def scopeKeyOf(path: Path): String =
    PlacementRepoIndex.bindScopeKey(path) match
      case Present(scope) => scope
      case Absent         => "unscoped"

  private def persistenceRepoFacts(root: Path): PersistenceRepoFacts =
    persistenceFactsCache.synchronized(persistenceFactsCache.getOrElseUpdate(root, buildPersistenceRepoFacts(root)))

  private def isViewRegistrationCall(call: MethodCallExpr): Boolean =
    maybeFromOptional(call.getScope) match
      case Present(innerCall: MethodCallExpr) =>
        innerCall.getNameAsString == "db" && innerCall.getArguments.isEmpty
      case _ => directReceiverName(call).exists(Set("db", "database").contains)

  private def hasAutoIncrementTrue(annotation: AnnotationExpr): Boolean =
    annotation match
      case normal: NormalAnnotationExpr =>
        normal.getPairs.asScala.exists { pair =>
          pair.getNameAsString == "autoIncrement" &&
          (unwrapExpression(pair.getValue) match
            case literal: BooleanLiteralExpr => literal.getValue
            case _                           => false)
        }
      case _ => false

  private def buildPersistenceRepoFacts(root: Path): PersistenceRepoFacts =
    val registeredViewsByScope   = mutable.Map.empty[String, mutable.Set[String]]
    val projectionClassesByScope = mutable.Map.empty[String, mutable.Set[String]]
    val autoIncrementByName      = mutable.Map.empty[String, mutable.Set[Boolean]]
    def addTo(map: mutable.Map[String, mutable.Set[String]], scope: String, name: String): Unit =
      map.getOrElseUpdate(scope, mutable.Set.empty) += name
    PlacementRepoIndex.walkJavaFiles(root).foreach { file =>
      Result.catching[Throwable](Files.readString(file)).toMaybe.foreach { text =>
        new JavaParser().parse(text).getResult.toMaybe.foreach { compilationUnit =>
          val scope      = scopeKeyOf(file)
          val resolution = annotationNameResolution(compilationUnit)
          compilationUnit.findAll(classOf[MethodCallExpr]).asScala.foreach { call =>
            if call.getNameAsString == "view" && call.getArguments.size() == 1 && isViewRegistrationCall(call) then
              unwrapExpression(call.getArgument(0)) match
                case classExpr: ClassExpr =>
                  classExpr.getType match
                    case classType: ClassOrInterfaceType =>
                      addTo(registeredViewsByScope, scope, classType.getNameAsString)
                    case _ => ()
                case _ => ()
          }
          compilationUnit.findAll(classOf[ClassOrInterfaceDeclaration]).asScala.foreach { owner =>
            val resolvedAnnotations = resolution.resolveAll(owner.getAnnotations.asScala.toSeq)
            val hasColumnField = owner.getFields.asScala.exists(field =>
              resolution.resolveAll(field.getAnnotations.asScala.toSeq).contains("core.framework.db.Column")
            )
            if hasColumnField && !resolvedAnnotations.contains("core.framework.db.Table")
            then addTo(projectionClassesByScope, scope, owner.getNameAsString)
            val primaryKeyFields = owner.getFields.asScala.filter { field =>
              field.getAnnotations.asScala.exists(annotation =>
                resolution.resolve(annotation.getNameAsString).contains("core.framework.db.PrimaryKey")
              )
            }
            if primaryKeyFields.nonEmpty then
              val autoIncrement = primaryKeyFields.exists { field =>
                field.getAnnotations.asScala.exists { annotation =>
                  resolution.resolve(annotation.getNameAsString).contains("core.framework.db.PrimaryKey") &&
                  hasAutoIncrementTrue(annotation)
                }
              }
              autoIncrementByName.getOrElseUpdate(owner.getNameAsString, mutable.Set.empty) += autoIncrement
          }
        }
      }
    }
    PersistenceRepoFacts(
      registeredViewsByScope.map((scope, names) => scope -> names.toSet).toMap,
      projectionClassesByScope.map((scope, names) => scope -> names.toSet).toMap,
      autoIncrementByName.map((name, flags) => name -> flags.toSet).toMap
    )
  end buildPersistenceRepoFacts

  private def projectionViewName(call: MethodCallExpr): Maybe[String] =
    unwrapExpression(call.getArgument(1)) match
      case classExpr: ClassExpr =>
        classExpr.getType match
          case classType: ClassOrInterfaceType if classType.getNameAsString.endsWith("View") =>
            Present(classType.getNameAsString)
          case _ => Absent
      case _ => Absent

  private def entityTypeName(expression: Expression, method: MethodDeclaration): Maybe[String] =
    unwrapExpression(expression) match
      case nameExpr: NameExpr =>
        val variableName = nameExpr.getNameAsString
        val fromVariable = method.findAll(classOf[VariableDeclarator]).asScala.toSeq.collectFirst {
          case variable if variable.getNameAsString == variableName => rawTypeText(variable.getType.asString)
        }
        val fromParameter = method.getParameters.asScala.toSeq.collectFirst {
          case parameter if parameter.getNameAsString == variableName => rawTypeText(parameter.getType.asString)
        }
        Maybe.fromOption(fromVariable.orElse(fromParameter))
      case creation: ObjectCreationExpr => Present(rawTypeText(creation.getType.asString))
      case _                            => Absent

  private def methodSqlContext(method: MethodDeclaration): MethodSqlContext =
    val variableInitializers = method
      .findAll(classOf[VariableDeclarator])
      .asScala
      .toSeq
      .flatMap { variable =>
        variable.getInitializer.toMaybe.map(initializer => (variable.getNameAsString, lineOf(variable), initializer))
      }
      .groupBy(_._1)
      .view
      .mapValues(_.map { case (_, line, initializer) => (line, initializer) }.sortBy(_._1))
      .toMap

    val stringBuilderDeclarations = method
      .findAll(classOf[VariableDeclarator])
      .asScala
      .toSeq
      .flatMap { variable =>
        variable.getInitializer.toMaybe.collect {
          case objectCreationExpr: ObjectCreationExpr
              if objectCreationExpr.getType.getNameAsString == "StringBuilder" =>
            val initialValue =
              Maybe.when(objectCreationExpr.getArguments.size() >= 1)(objectCreationExpr.getArgument(0))
            variable.getNameAsString -> (lineOf(variable), initialValue)
        }
      }
      .toMap

    val stringBuilderAppends = method
      .findAll(classOf[MethodCallExpr])
      .asScala
      .toSeq
      .flatMap { methodCallExpr =>
        Maybe
          .when(
            methodCallExpr.getNameAsString == "append" && methodCallExpr.getArguments.size() == 1
          ) {
            directReceiverName(methodCallExpr)
              .filter(stringBuilderDeclarations.contains)
              .map(builderName => builderName -> (lineOf(methodCallExpr), methodCallExpr.getArgument(0)))
          }
          .flatten
      }
      .groupBy(_._1)
      .view
      .mapValues(_.map(_._2).sortBy(_._1))
      .toMap

    MethodSqlContext(variableInitializers, stringBuilderDeclarations, stringBuilderAppends)
  end methodSqlContext

  private def isSqlDatabaseCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getArguments.size() >= 1 &&
      Set("select", "selectOne", "execute").contains(methodCallExpr.getNameAsString) &&
      methodCallExpr.getScope.toMaybe.exists {
        case nameExpr: NameExpr =>
          nameExpr.getNameAsString == "database" || nameExpr.getNameAsString.endsWith("Repository")
        case fieldAccessExpr: FieldAccessExpr if fieldAccessExpr.getScope.isThisExpr =>
          fieldAccessExpr.getNameAsString == "database" || fieldAccessExpr.getNameAsString.endsWith("Repository")
        case _ =>
          false
      }

  private def isDatabaseExecuteCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "execute" &&
      methodCallExpr.getArguments.size() >= 1 &&
      directReceiverName(methodCallExpr).contains("database")

  private def isStringsFormatCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "format" &&
      methodCallExpr.getArguments.size() >= 1 &&
      methodCallExpr.getScope.toMaybe.exists(_.toString == "Strings")

  private def isCollectorsJoiningCommaCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "joining" &&
        methodCallExpr.getArguments.size() == 1 &&
        methodCallExpr.getScope.toMaybe.exists(_.toString == "Collectors") &&
        (methodCallExpr.getArgument(0) match
          case literalStringValueExpr: LiteralStringValueExpr => literalStringValueExpr.getValue == ","
          case _                                              => false)
      case _ =>
        false

  private def methodCallWithScope(methodCallExpr: MethodCallExpr, name: String): Maybe[MethodCallExpr] =
    methodCallExpr.getScope.toMaybe.collect {
      case innerMethodCallExpr: MethodCallExpr if innerMethodCallExpr.getNameAsString == name =>
        innerMethodCallExpr
    }

  private def literalValues(expression: Expression): Seq[String] =
    expression.findAll(classOf[LiteralStringValueExpr]).asScala.toSeq.map(_.getValue)

  private def isQuotedValuePlaceholderCollector(methodCallExpr: MethodCallExpr): Boolean =
    Maybe
      .when(
        methodCallExpr.getNameAsString == "collect" &&
          methodCallExpr.getArguments.size() == 1 &&
          isCollectorsJoiningCommaCall(methodCallExpr.getArgument(0))
      )(methodCallExpr)
      .flatMap(methodCallWithScope(_, "map"))
      .flatMap(mapCall =>
        Maybe.when(mapCall.getArguments.size() == 1)(mapCall.getArgument(0)).flatMap(mapLambdaFieldExpression)
      )
      .exists { lambdaBody =>
        val lambdaLiteralValues = literalValues(lambdaBody)
        lambdaLiteralValues.contains("\"") ||
        lambdaLiteralValues.contains("'") ||
        lambdaBody.toString.contains("\\\"")
      }

  private def isAllCapsConstantName(name: String): Boolean =
    name.matches("[A-Z][A-Z0-9_]*")

  private def isDbStringUtilStructureCall(methodCallExpr: MethodCallExpr): Boolean =
    Set("placeHolderText", "tableName", "joinAnd", "joinOr").contains(methodCallExpr.getNameAsString) &&
      methodCallExpr.getScope.toMaybe.exists(_.toString.contains("DBStringUtil"))

  private def isValueExpression(
      expression: Expression,
      methodSqlContext: MethodSqlContext,
      seenVariables: Set[String] = Set.empty
  ): Boolean =
    unwrapExpression(expression) match
      case _: LiteralStringValueExpr | _: NullLiteralExpr => false
      case _: ConditionalExpr                             => false
      case _: ObjectCreationExpr                          => false
      case castExpr: CastExpr => isValueExpression(castExpr.getExpression, methodSqlContext, seenVariables)
      case nameExpr: NameExpr =>
        val variableName = nameExpr.getNameAsString
        if isAllCapsConstantName(variableName) || seenVariables.contains(variableName) then false
        else
          latestVariableInitializer(methodSqlContext, variableName, lineOf(expression)) match
            case Present(initializer) =>
              isValueExpression(initializer, methodSqlContext, seenVariables + variableName)
            case Absent => true
      case fieldAccessExpr: FieldAccessExpr =>
        !isAllCapsConstantName(fieldAccessExpr.getNameAsString)
      case methodCallExpr: MethodCallExpr =>
        if isDbStringUtilStructureCall(methodCallExpr) || isTableAnnotationNameCall(methodCallExpr) then false
        else if isQuotedValuePlaceholderCollector(methodCallExpr) then false
        else if isStringsFormatCall(methodCallExpr) && methodCallExpr.getArguments.size() >= 1 then
          methodCallExpr.getArguments.asScala.toSeq
            .drop(1)
            .exists(argument => isValueExpression(argument, methodSqlContext, seenVariables))
        else if methodCallExpr.getNameAsString == "toString" && methodCallExpr.getArguments.isEmpty &&
          directReceiverName(methodCallExpr).exists(methodSqlContext.stringBuilderInitializers.contains)
        then false
        else if isManualPlaceholderCollectorShape(methodCallExpr) then false
        else true
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.PLUS =>
        isValueExpression(binaryExpr.getLeft, methodSqlContext, seenVariables) ||
        isValueExpression(binaryExpr.getRight, methodSqlContext, seenVariables)
      case _ => true
    end match
  end isValueExpression

  private def isManualPlaceholderCollectorShape(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "collect" &&
      methodCallExpr.getArguments.size() == 1 &&
      isCollectorsJoiningCommaCall(methodCallExpr.getArgument(0)) &&
      methodCallWithScope(methodCallExpr, "map").isDefined

  private def isTableAnnotationNameCall(methodCallExpr: MethodCallExpr): Boolean =
    methodCallExpr.getNameAsString == "name" &&
      methodCallExpr.getArguments.isEmpty &&
      methodCallExpr.getScope.toMaybe.exists {
        case innerMethodCallExpr: MethodCallExpr =>
          innerMethodCallExpr.getNameAsString == "getAnnotation" &&
          innerMethodCallExpr.getArguments.size() == 1 &&
          innerMethodCallExpr.getArgument(0).toString == "Table.class" &&
          innerMethodCallExpr.getScope.toMaybe.exists(_.toString.endsWith(".class"))
        case _ =>
          false
      }

  private def latestVariableInitializer(
      methodSqlContext: MethodSqlContext,
      variableName: String,
      cutoffLine: Int
  ): Maybe[Expression] =
    Maybe
      .fromOption(
        methodSqlContext.localVariableInitializers
          .getOrElse(variableName, Nil)
          .filter { case (line, _) => line <= cutoffLine }
          .lastOption
      )
      .map(_._2)

  private def stringBuilderAnalysis(
      methodSqlContext: MethodSqlContext,
      builderName: String,
      cutoffLine: Int,
      seenBuilders: Set[String],
      seenVariables: Set[String]
  ): SqlStringAnalysis =
    if seenBuilders.contains(builderName) then SqlStringAnalysis.empty
    else
      val initialValueAnalysis = Maybe
        .fromOption(methodSqlContext.stringBuilderInitializers.get(builderName))
        .filter { case (line, _) => line <= cutoffLine }
        .flatMap(_._2)
        .map(expression =>
          sqlStringAnalysis(expression, methodSqlContext, cutoffLine, seenVariables, seenBuilders + builderName)
        )
        .getOrElse(SqlStringAnalysis.empty)

      methodSqlContext.stringBuilderAppends
        .getOrElse(builderName, Nil)
        .filter { case (line, _) => line <= cutoffLine }
        .foldLeft(initialValueAnalysis) { case (acc, (_, appendExpression)) =>
          val appendAnalysis =
            sqlStringAnalysis(appendExpression, methodSqlContext, cutoffLine, seenVariables, seenBuilders + builderName)
          val appendedValue =
            acc.textFragments.nonEmpty && looksLikeSql(acc.sqlText) && isValueExpression(
              appendExpression,
              methodSqlContext
            )
          acc
            .combine(appendAnalysis)
            .copy(hasEmbeddedValueExpression =
              appendedValue || acc.hasEmbeddedValueExpression || appendAnalysis.hasEmbeddedValueExpression
            )
        }

  private def sqlStringAnalysis(
      expression: Expression,
      methodSqlContext: MethodSqlContext,
      cutoffLine: Int,
      seenVariables: Set[String] = Set.empty,
      seenBuilders: Set[String] = Set.empty
  ): SqlStringAnalysis =
    val expressionLine = lineOf(expression)
    val analysisCutoff = if expressionLine >= 0 then math.min(cutoffLine, expressionLine) else cutoffLine

    unwrapExpression(expression) match
      case literalStringValueExpr: LiteralStringValueExpr =>
        SqlStringAnalysis(textFragments = Seq(literalStringValueExpr.getValue))
      case nameExpr: NameExpr =>
        val variableName = nameExpr.getNameAsString
        if seenVariables.contains(variableName) then SqlStringAnalysis.empty
        else
          latestVariableInitializer(methodSqlContext, variableName, analysisCutoff)
            .map(initializer =>
              sqlStringAnalysis(
                initializer,
                methodSqlContext,
                analysisCutoff,
                seenVariables + variableName,
                seenBuilders
              )
            )
            .getOrElse(SqlStringAnalysis.empty)
      case binaryExpr: BinaryExpr if binaryExpr.getOperator == BinaryExpr.Operator.PLUS =>
        val leftAnalysis =
          sqlStringAnalysis(binaryExpr.getLeft, methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
        val rightAnalysis =
          sqlStringAnalysis(binaryExpr.getRight, methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
        val embeddedValue =
          (leftAnalysis.textFragments.nonEmpty && isValueExpression(binaryExpr.getRight, methodSqlContext)) ||
            (rightAnalysis.textFragments.nonEmpty && isValueExpression(binaryExpr.getLeft, methodSqlContext))
        leftAnalysis
          .combine(rightAnalysis)
          .copy(hasEmbeddedValueExpression =
            embeddedValue || leftAnalysis.hasEmbeddedValueExpression || rightAnalysis.hasEmbeddedValueExpression
          )
      case methodCallExpr: MethodCallExpr if isStringsFormatCall(methodCallExpr) =>
        val templateAnalysis = sqlStringAnalysis(
          methodCallExpr.getArgument(0),
          methodSqlContext,
          analysisCutoff,
          seenVariables,
          seenBuilders
        )
        val formatArgEmbedded = methodCallExpr.getArguments.asScala.toSeq
          .drop(1)
          .exists(argument => isValueExpression(argument, methodSqlContext, seenVariables))
        methodCallExpr.getArguments.asScala.toSeq
          .drop(1)
          .foldLeft(templateAnalysis) { case (acc, argument) =>
            acc.combine(sqlStringAnalysis(argument, methodSqlContext, analysisCutoff, seenVariables, seenBuilders))
          }
          .copy(hasEmbeddedValueExpression = formatArgEmbedded || templateAnalysis.hasEmbeddedValueExpression)
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "toString" &&
            methodCallExpr.getArguments.isEmpty =>
        methodCallExpr.getScope.toMaybe.flatMap(directReceiverName) match
          case Present(builderName) if methodSqlContext.stringBuilderInitializers.contains(builderName) =>
            stringBuilderAnalysis(methodSqlContext, builderName, analysisCutoff, seenBuilders, seenVariables)
          case _ =>
            SqlStringAnalysis.empty
      case methodCallExpr: MethodCallExpr if isQuotedValuePlaceholderCollector(methodCallExpr) =>
        SqlStringAnalysis(hasQuotedValuePlaceholderText = true)
      case methodCallExpr: MethodCallExpr if isTableAnnotationNameCall(methodCallExpr) =>
        SqlStringAnalysis(hasTableNameReflection = true)
      case _ =>
        SqlStringAnalysis.empty
    end match
  end sqlStringAnalysis

  private def normalizedSql(text: String): String =
    text.replaceAll("\\s+", " ").trim

  private def looksLikeSql(text: String): Boolean =
    val normalized = normalizedSql(text).toUpperCase
    normalized.startsWith("SELECT ") ||
    normalized.startsWith("DELETE FROM ") ||
    normalized.startsWith("UPDATE ") ||
    normalized.startsWith("INSERT INTO ")

  private def containsWildcardSelect(sqlText: String): Boolean =
    normalizedSql(sqlText).matches("(?i).*\\bSELECT\\s+\\*\\s+FROM\\b.*")

  private def containsSingleQuote(sqlText: String): Boolean =
    sqlText.replaceAll("'\\$[A-Za-z0-9_.$]*'", "").contains("'")

  private def isSimpleRepositoryPartialUpdateCandidate(sqlText: String): Boolean =
    val normalized = normalizedSql(sqlText)
    """(?i)^UPDATE\s+[A-Za-z0-9_`]+\s+SET\s+(.+)\s+WHERE\s+(.+)$""".r
      .findFirstMatchIn(normalized)
      .exists { matched =>
        val setClause   = matched.group(1)
        val whereClause = matched.group(2)
        val assignments = setClause.split(",").map(_.trim).toSeq

        assignments.nonEmpty &&
        assignments.forall(_.matches("""(?i)^[A-Za-z0-9_`]+\s*=\s*\?$""")) &&
        whereClause.matches("""(?i)^id\s*=\s*\?(\s+AND\s+[A-Za-z0-9_`]+\s*=\s*\?)*$""")
      }

  private def sqlCallExtractions(method: MethodDeclaration): Seq[SqlCallExtraction] =
    val methodContext = methodSqlContext(method)

    methodBody(method).toChunk.flatMap { body =>
      body
        .findAll(classOf[MethodCallExpr])
        .asScala
        .toSeq
        .collect {
          case methodCallExpr if isSqlDatabaseCall(methodCallExpr) =>
            val sqlAnalysis = sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr))
            Maybe.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
              SqlCallExtraction(methodCallExpr, sqlAnalysis)
            }
        }
        .flatten
    }

  private def sqlConstructionAnalyses(method: MethodDeclaration): Seq[(Node, SqlStringAnalysis)] =
    val methodContext = methodSqlContext(method)

    methodBody(method).toChunk.flatMap { body =>
      val stringBuilderAppendAnalyses = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap {
        case methodCallExpr
            if methodCallExpr.getNameAsString == "append" &&
              methodCallExpr.getArguments.size() == 1 &&
              directReceiverName(methodCallExpr).exists(methodContext.stringBuilderInitializers.contains) =>
          val sqlAnalysis = sqlStringAnalysis(methodCallExpr.getArgument(0), methodContext, lineOf(methodCallExpr))
          Maybe.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
            methodCallExpr -> sqlAnalysis
          }
        case _ =>
          Nil
      }

      val stringsFormatAnalyses = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap {
        case methodCallExpr if isStringsFormatCall(methodCallExpr) =>
          val sqlAnalysis = sqlStringAnalysis(methodCallExpr, methodContext, lineOf(methodCallExpr))
          Maybe.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
            methodCallExpr -> sqlAnalysis
          }
        case _ =>
          Nil
      }

      stringBuilderAppendAnalyses ++ stringsFormatAnalyses
    }
  end sqlConstructionAnalyses

  private def sqlConstructionFinding(
      context: JavaLintContext,
      lineNode: Node,
      rule: String,
      message: String
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(lineNode),
      rule = rule,
      message = message
    )

  private enum WriteKind:
    case CollectionWrite(methodName: String)
    case RepositoryWrite(methodName: String)
    case DatabaseExecuteWrite
    case DatabaseExecuteVariableWrite
    def isStrictBatchKind: Boolean = this match
      case CollectionWrite(methodName)  => Set("replace", "insert", "upsert").contains(methodName)
      case RepositoryWrite(methodName)  => Set("insert", "upsert", "insertIgnore").contains(methodName)
      case DatabaseExecuteWrite         => true
      case DatabaseExecuteVariableWrite => false
    def strictBatchCall: String = this match
      case CollectionWrite("insert")       => "bulkInsert"
      case CollectionWrite(_)              => "bulkReplace"
      case RepositoryWrite("insert")       => "batchInsert"
      case RepositoryWrite("insertIgnore") => "batchInsertIgnore"
      case RepositoryWrite(_)              => "batchUpsert"
      case DatabaseExecuteWrite            => "batchExecute"
      case DatabaseExecuteVariableWrite    => "batchExecute"
  end WriteKind

  private final case class SingleDocWriteLoopSite(
      write: Node,
      writeMethodName: String,
      writeKind: WriteKind,
      loop: Node,
      loopMethod: MethodDeclaration,
      helperCallOpt: Maybe[MethodCallExpr],
      helperMethodOpt: Maybe[MethodDeclaration],
      persistenceScope: Node
  )

  private def receiverCollectionOrRepositoryName(call: MethodCallExpr): Maybe[String] =
    call.getScope.toMaybe
      .collect {
        case nameExpr: NameExpr           => nameExpr.getNameAsString
        case fieldAccess: FieldAccessExpr => fieldAccess.getNameAsString
      }
      .filter(name => name.endsWith("Collection") || name.endsWith("Repository"))

  private def storageReceiverName(call: MethodCallExpr): Maybe[String] =
    call.getScope.toMaybe.collect {
      case nameExpr: NameExpr           => nameExpr.getNameAsString
      case fieldAccess: FieldAccessExpr => fieldAccess.getNameAsString
    }

  private def writeKindFor(methodName: String, receiverName: String): Maybe[WriteKind] =
    if receiverName == "database" then Maybe.when(methodName == "execute")(WriteKind.DatabaseExecuteWrite)
    else if receiverName.endsWith("Repository") then
      Maybe.when(
        Set("replace", "insert", "upsert", "insertIgnore", "update", "partialUpdate").contains(methodName)
      )(WriteKind.RepositoryWrite(methodName))
    else if receiverName.endsWith("Collection") then
      Maybe.when(Set("replace", "insert", "upsert", "update").contains(methodName))(
        WriteKind.CollectionWrite(methodName)
      )
    else Absent

  private def isLoopConstruct(node: Node): Boolean =
    node match
      case _: ForStmt | _: ForEachStmt | _: WhileStmt | _: DoStmt => true
      case call: MethodCallExpr                                   => call.getNameAsString == "forEach"
      case _                                                      => false

  /** Walks up from a write call to the enclosing method boundary and reports which comes first: a loop construct (Left)
    * or a try-with-catch that isolates this single document (Right). Absent = no loop and no per-doc try around the
    * write inside its own method.
    */

  private def isPerDocIsolationTry(tryStmt: TryStmt): Boolean =
    !tryStmt.getCatchClauses.isEmpty &&
      tryStmt.getCatchClauses.asScala.forall(catchClause => !containsThrowStatement(catchClause.getBody))

  private def firstLoopOrPerDocTry(node: Node): Maybe[Result[Node, TryStmt]] =
    node.getParentNode.toMaybe.flatMap {
      case _: MethodDeclaration                              => Absent
      case tryStmt: TryStmt if isPerDocIsolationTry(tryStmt) => Present(Result.succeed(tryStmt))
      case parent if isLoopConstruct(parent)                 => Present(Result.fail(parent))
      case parent                                            => firstLoopOrPerDocTry(parent)
    }

  private def rangeContains(outer: Node, inner: Node): Boolean =
    (for
      outerRange <- outer.getRange.toMaybe
      innerRange <- inner.getRange.toMaybe
    yield outerRange.contains(innerRange)).getOrElse(false)

  private def isIdEqualityCall(call: MethodCallExpr): Boolean =
    call.getNameAsString == "eq" &&
      call.getArguments.size >= 1 &&
      unwrapExpression(call.getArgument(0)).toString == "\"_id\""

  private def containsIdEquality(node: Node): Boolean =
    (node match
      case call: MethodCallExpr => isIdEqualityCall(call)
      case _                    => false
    ) ||
      node.findAll(classOf[MethodCallExpr]).asScala.exists(isIdEqualityCall)

  private def containsCollectionFindById(node: Node): Boolean =
    node.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      call.getNameAsString == "find" &&
      receiverCollectionOrRepositoryName(call).isDefined &&
      call.getArguments.asScala.exists(containsIdEquality)
    }

  private def pointLookupVariableNames(method: MethodDeclaration): Set[String] =
    method
      .findAll(classOf[VariableDeclarator])
      .asScala
      .collect {
        case variable if variable.getInitializer.toMaybe.exists(containsCollectionFindById) => variable.getNameAsString
      }
      .toSet

  private def loopUsesPointLookup(loop: Node, method: MethodDeclaration): Boolean =
    val pointLookupNames = pointLookupVariableNames(method)
    containsCollectionFindById(loop) ||
    pointLookupNames.nonEmpty && loop
      .findAll(classOf[NameExpr])
      .asScala
      .exists(name => pointLookupNames.contains(name.getNameAsString))

  private def isEffectBoundaryType(typeName: String): Boolean =
    val rawType = rawTypeName(typeName)
    rawType == "Database" || Set("Client", "WebService", "Service", "Executor", "Publisher", "Cache").exists(
      rawType.endsWith
    )

  private def effectBoundaryFieldNames(fileIndex: JavaLintFileIndex): Set[String] =
    fileIndex.fieldDeclarations.flatMap { field =>
      Maybe
        .when(isEffectBoundaryType(field.getElementType.asString)) {
          field.getVariables.asScala.toSeq.map(_.getNameAsString)
        }
        .getOrElse(Nil)
    }.toSet

  private def containsEffectBoundary(node: Node, effectBoundaryNames: Set[String]): Boolean =
    node.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      call.getNameAsString == "beginTransaction" || directReceiverName(call).exists(effectBoundaryNames.contains)
    }

  private def hasOtherPersistenceOperation(scope: Node, write: Node): Boolean =
    scope.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
      receiverCollectionOrRepositoryName(call).isDefined && call.ne(write)
    }

  private def hasPerItemIsolationAtCall(site: SingleDocWriteLoopSite): Boolean =
    site.helperCallOpt.flatMap(firstLoopOrPerDocTry).exists(_.isSuccess)

  private def isLocalHelperInvocation(call: MethodCallExpr): Boolean =
    call.getScope.isEmpty || call.getScope.toMaybe.exists(_.isThisExpr)

  private def hasCompetingLocalLoopCall(site: SingleDocWriteLoopSite): Boolean =
    site.helperCallOpt.exists { helperCall =>
      site.loop.findAll(classOf[MethodCallExpr]).asScala.exists { call =>
        call.ne(helperCall) &&
        call.getNameAsString != "forEach" &&
        isLocalHelperInvocation(call)
      }
    }

  private def isHighConfidenceBatchSite(site: SingleDocWriteLoopSite, effectBoundaryNames: Set[String]): Boolean =
    !loopUsesPointLookup(site.loop, site.loopMethod) &&
      !containsEffectBoundary(site.loop, effectBoundaryNames) &&
      !containsEffectBoundary(site.persistenceScope, effectBoundaryNames) &&
      !hasOtherPersistenceOperation(site.persistenceScope, site.write) &&
      !hasPerItemIsolationAtCall(site) &&
      !hasCompetingLocalLoopCall(site)

  private def isLoopWriteCall(call: MethodCallExpr): Boolean =
    storageReceiverName(call).flatMap(receiver => writeKindFor(call.getNameAsString, receiver)).isDefined

  private def loopWriteSitesIn(body: Node, method: MethodDeclaration): Seq[(Node, String, WriteKind)] =
    val methodContext = methodSqlContext(method)
    val callSites = body.findAll(classOf[MethodCallExpr]).asScala.toSeq.flatMap { call =>
      val writeNode: Node = call
      storageReceiverName(call)
        .flatMap(receiver => writeKindFor(call.getNameAsString, receiver))
        .flatMap { kind =>
          kind match
            case WriteKind.DatabaseExecuteWrite =>
              if call.getArguments.size() >= 1 then
                val sqlAnalysis = sqlStringAnalysis(call.getArgument(0), methodContext, lineOf(call))
                val executeKind =
                  if sqlAnalysis.hasEmbeddedValueExpression then WriteKind.DatabaseExecuteVariableWrite
                  else WriteKind.DatabaseExecuteWrite
                Maybe.when(sqlAnalysis.sqlText.nonEmpty && looksLikeSql(sqlAnalysis.sqlText)) {
                  (writeNode, call.getNameAsString, executeKind)
                }
              else Absent
            case _ => Present((writeNode, call.getNameAsString, kind))
        }
        .toChunk
    }
    val referenceSites = body.findAll(classOf[MethodReferenceExpr]).asScala.toSeq.flatMap { reference =>
      val writeNode: Node = reference
      val receiverName = reference.getScope match
        case nameExpr: NameExpr           => Present(nameExpr.getNameAsString)
        case fieldAccess: FieldAccessExpr => Present(fieldAccess.getNameAsString)
        case typeExpr: TypeExpr           => Present(rawTypeText(typeExpr.getType.asString))
        case _                            => Absent
      receiverName
        .flatMap(name => writeKindFor(reference.getIdentifier, name))
        .map { kind =>
          (writeNode, reference.getIdentifier, kind)
        }
        .toChunk
    }
    callSites ++ referenceSites
  end loopWriteSitesIn

  private def singleDocWriteLoopSites(fileIndex: JavaLintFileIndex): Seq[SingleDocWriteLoopSite] =
    val methodsByName =
      fileIndex.methodDeclarations
        .flatMap(method => methodBody(method).map(body => method.getNameAsString -> (method, body)))
        .groupMap(_._1)(_._2)

    val directSites =
      fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          loopWriteSitesIn(body, method).flatMap { case (write, methodName, kind) =>
            firstLoopOrPerDocTry(write).collect { case Result.Failure(loop) =>
              SingleDocWriteLoopSite(write, methodName, kind, loop, method, Absent, Absent, loop)
            }
          }
        }
      }

    val hopSites =
      fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          val loops = body.findAll(classOf[Node]).asScala.toSeq.filter(isLoopConstruct)
          loops.flatMap { loop =>
            body
              .findAll(classOf[MethodCallExpr])
              .asScala
              .toSeq
              .filter(call => !isLoopWriteCall(call) && call.getNameAsString != method.getNameAsString)
              .filter(call => rangeContains(loop, call))
              .filterNot(call => firstLoopOrPerDocTry(call).exists(_.isSuccess))
              .flatMap { helperCall =>
                methodsByName.getOrElse(helperCall.getNameAsString, Nil).flatMap { case (helperMethod, helperBody) =>
                  loopWriteSitesIn(helperBody, helperMethod).flatMap { case (write, methodName, kind) =>
                    Maybe.when(firstLoopOrPerDocTry(write).isEmpty) {
                      SingleDocWriteLoopSite(
                        write,
                        methodName,
                        kind,
                        loop,
                        method,
                        Present(helperCall),
                        Present(helperMethod),
                        helperBody
                      )
                    }
                  }
                }
              }
          }
        }
      }

    (directSites ++ hopSites)
      .groupBy(site => lineOf(site.write))
      .values
      .flatMap(_.headOption)
      .toSeq
      .sortBy(site => (lineOf(site.write), site.writeMethodName))
  end singleDocWriteLoopSites

  private def strictBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    val batchCall = site.writeKind.strictBatchCall
    site.helperMethodOpt match
      case Present(helperMethod) =>
        s"single-document write '${site.writeMethodName}' in '${helperMethod.getNameAsString}' runs once per iteration of the loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'; collect rows and use one guarded $batchCall (skill db-mongo-operations.md > Batch persistence)"
      case Absent =>
        s"single-document write '${site.writeMethodName}' runs once per loop iteration (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'); collect rows and use one guarded $batchCall (skill db-mongo-operations.md > Batch persistence)"

  private def candidateBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    s"loop-reachable single-document write '${site.writeMethodName}' is a batch-persistence candidate, but cardinality or effect boundaries are not mechanically proven safe; review before batching (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}')"

  private def batchWriteFinding(
      context: JavaLintContext,
      site: SingleDocWriteLoopSite,
      rule: String,
      message: String,
      severity: Severity = Severity.Error
  ): LintFinding =
    LintFinding(
      file = context.displayPath,
      line = lineOf(site.write),
      rule = rule,
      severity = severity,
      message = message
    )
end SqlPersistenceRules
