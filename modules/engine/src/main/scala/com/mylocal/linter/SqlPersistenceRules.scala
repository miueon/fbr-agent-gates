package com.mylocal.linter
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.body.{MethodDeclaration, VariableDeclarator}
import com.github.javaparser.ast.expr.{
  BinaryExpr,
  Expression,
  FieldAccessExpr,
  LiteralStringValueExpr,
  MethodCallExpr,
  NameExpr,
  ObjectCreationExpr
}
import com.github.javaparser.ast.stmt.{DoStmt, ForEachStmt, ForStmt, TryStmt, WhileStmt}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

import scala.jdk.CollectionConverters.*

final case class SqlStringAnalysis(
    textFragments: Seq[String] = Nil,
    hasManualPlaceholderText: Boolean = false,
    hasTableNameReflection: Boolean = false
):
  def combine(other: SqlStringAnalysis): SqlStringAnalysis =
    SqlStringAnalysis(
      textFragments = textFragments ++ other.textFragments,
      hasManualPlaceholderText = hasManualPlaceholderText || other.hasManualPlaceholderText,
      hasTableNameReflection = hasTableNameReflection || other.hasTableNameReflection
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
      case sqlCallExtraction if sqlCallExtraction.sqlAnalysis.hasManualPlaceholderText =>
        sqlConstructionFinding(
          context,
          sqlCallExtraction.call,
          "sql-prefer-dbstringutil-placeholder-text",
          "SQL assembles IN-clause placeholder text manually; prefer DBStringUtil.placeHolderText(values) and bind the values as DB params"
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
      .filter(site => isHighConfidenceBatchSite(site, effectBoundaryNames))
      .map(site => batchWriteFinding(context, site, "no-single-doc-write-in-loop", strictBatchWriteMessage(site)))

  val noSingleDocWriteInLoopApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaNonTestOrFixturePath(context.displayPath)

  val scanSingleDocWriteInLoopCandidate: RuleScan = (context, fileIndex, _) =>
    val effectBoundaryNames = effectBoundaryFieldNames(fileIndex)
    singleDocWriteLoopSites(fileIndex)
      .filterNot(site => isHighConfidenceBatchSite(site, effectBoundaryNames))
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

  private def isManualPlaceholderCollector(methodCallExpr: MethodCallExpr): Boolean =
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
        val lambdaText          = lambdaBody.toString
        lambdaLiteralValues.contains("?") ||
        lambdaLiteralValues.contains("\"") ||
        lambdaLiteralValues.contains("'") ||
        lambdaText.contains("?") ||
        lambdaText.contains("\"") ||
        lambdaText.contains("\\\"") ||
        lambdaText.contains("'")
      }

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
          acc.combine(
            sqlStringAnalysis(appendExpression, methodSqlContext, cutoffLine, seenVariables, seenBuilders + builderName)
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
        sqlStringAnalysis(binaryExpr.getLeft, methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
          .combine(
            sqlStringAnalysis(binaryExpr.getRight, methodSqlContext, analysisCutoff, seenVariables, seenBuilders)
          )
      case methodCallExpr: MethodCallExpr if isStringsFormatCall(methodCallExpr) =>
        val templateAnalysis = sqlStringAnalysis(
          methodCallExpr.getArgument(0),
          methodSqlContext,
          analysisCutoff,
          seenVariables,
          seenBuilders
        )
        methodCallExpr.getArguments.asScala.toSeq.drop(1).foldLeft(templateAnalysis) { case (acc, argument) =>
          acc.combine(sqlStringAnalysis(argument, methodSqlContext, analysisCutoff, seenVariables, seenBuilders))
        }
      case methodCallExpr: MethodCallExpr
          if methodCallExpr.getNameAsString == "toString" &&
            methodCallExpr.getArguments.isEmpty =>
        methodCallExpr.getScope.toMaybe.flatMap(directReceiverName) match
          case Present(builderName) if methodSqlContext.stringBuilderInitializers.contains(builderName) =>
            stringBuilderAnalysis(methodSqlContext, builderName, analysisCutoff, seenBuilders, seenVariables)
          case _ =>
            SqlStringAnalysis.empty
      case methodCallExpr: MethodCallExpr if isManualPlaceholderCollector(methodCallExpr) =>
        SqlStringAnalysis(hasManualPlaceholderText = true)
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
    sqlText.contains("'")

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

  private val singleDocWriteMethodNames = Set("replace", "insert", "upsert")

  private final case class SingleDocWriteLoopSite(
      write: MethodCallExpr,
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

  private def isSingleDocWriteCall(call: MethodCallExpr): Boolean =
    singleDocWriteMethodNames.contains(call.getNameAsString) &&
      receiverCollectionOrRepositoryName(call).isDefined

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

  private def hasOtherPersistenceOperation(scope: Node, write: MethodCallExpr): Boolean =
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

  private def singleDocWriteLoopSites(fileIndex: JavaLintFileIndex): Seq[SingleDocWriteLoopSite] =
    val methodsByName =
      fileIndex.methodDeclarations
        .flatMap(method => methodBody(method).map(body => method.getNameAsString -> (method, body)))
        .groupMap(_._1)(_._2)

    val directSites =
      fileIndex.methodDeclarations.flatMap { method =>
        methodBody(method).toChunk.flatMap { body =>
          body
            .findAll(classOf[MethodCallExpr])
            .asScala
            .toSeq
            .filter(isSingleDocWriteCall)
            .flatMap { write =>
              firstLoopOrPerDocTry(write).collect { case Result.Failure(loop) =>
                SingleDocWriteLoopSite(write, loop, method, Absent, Absent, loop)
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
              .filter(call => !isSingleDocWriteCall(call) && call.getNameAsString != method.getNameAsString)
              .filter(call => rangeContains(loop, call))
              .filterNot(call => firstLoopOrPerDocTry(call).exists(_.isSuccess))
              .flatMap { helperCall =>
                methodsByName.getOrElse(helperCall.getNameAsString, Nil).flatMap { case (helperMethod, helperBody) =>
                  helperBody
                    .findAll(classOf[MethodCallExpr])
                    .asScala
                    .toSeq
                    .filter(isSingleDocWriteCall)
                    .flatMap { write =>
                      Maybe.when(firstLoopOrPerDocTry(write).isEmpty) {
                        SingleDocWriteLoopSite(
                          write,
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
      .sortBy(site => (lineOf(site.write), site.write.getNameAsString))
  end singleDocWriteLoopSites

  private def strictBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    site.helperMethodOpt match
      case Present(helperMethod) =>
        s"single-document write '${site.write.getNameAsString}' in '${helperMethod.getNameAsString}' runs once per iteration of the loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'; collect rows and use one guarded bulkReplace/bulkInsert (skill db-mongo-operations.md > Batch persistence)"
      case Absent =>
        s"single-document write '${site.write.getNameAsString}' runs once per loop iteration (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}'); collect rows and use one guarded bulkReplace/bulkInsert (skill db-mongo-operations.md > Batch persistence)"

  private def candidateBatchWriteMessage(site: SingleDocWriteLoopSite): String =
    s"loop-reachable single-document write '${site.write.getNameAsString}' is a batch-persistence candidate, but cardinality or effect boundaries are not mechanically proven safe; review before batching (loop at line ${lineOf(site.loop)} in '${site.loopMethod.getNameAsString}')"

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
