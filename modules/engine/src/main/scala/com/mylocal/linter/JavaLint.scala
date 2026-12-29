package com.mylocal.linter

import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.body.{FieldDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.{AssignExpr, MethodCallExpr}
import com.github.javaparser.ast.stmt.ReturnStmt
import com.github.javaparser.symbolsolver.JavaSymbolSolver
import com.github.javaparser.symbolsolver.resolution.typesolvers.{
  CombinedTypeSolver,
  JarTypeSolver,
  JavaParserTypeSolver,
  ReflectionTypeSolver
}
import com.github.javaparser.{JavaParser, ParserConfiguration}
import com.mylocal.tooling.{
  ClasspathSnapshot,
  GradleClasspath,
  LintFinding,
  ModuleSourceRoots,
  RepoMetadata,
  RepoModule,
  RuleFilter,
  ScanCliOptions,
  ScanReport,
  SourceSet
}
import kyo.*

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

enum JavaLintResult:
  case Help(lines: List[String])
  case Usage(lines: List[String])
  case Completed(report: ScanReport)
  case Incomplete(diagnostics: List[String])

object JavaLint:
  private lazy val rules: Seq[JavaLintRule] = Seq(
    deterministicSchemaStyleRule,
    noSystemOutRule,
    thinServiceRelayRule,
    noNarrativeClassJavadocRule,
    closedSetStringStateRule,
    trivialConverterWrapperRule,
    publicOrDomainNullReturnRule,
    dtoApiFieldNoRawArrayRule,
    noDtoRecordContractRule,
    dtoRequestResponsePublicFieldsOnlyRule,
    dtoNoInlineDefaultForOptionalObjectRule,
    boBoundaryDtoSeparationRule,
    boMutationOperatorRequiredRule,
    dtoNestedTypeMustBeStaticRule,
    wireEnumViewSuffixRequiredRule,
    noEnumDualContractAnnotationsRule,
    dtoBooleanWrapperRequiredRule,
    webserviceVerbHttpMethodMatchRule,
    webserviceImplNamingRule,
    builderConverterClassShapeRule,
    noRedundantEnumNameAccessorRule,
    injectFieldNameFromTypeRule,
    noOptionalFieldOrParameterRule,
    noDefaultOnExhaustiveSwitchRule,
    enumValueOfNameTotalityRule,
    webserviceExactlyOneHttpMethodRule,
    webserviceMethodRequiresPathRule,
    webservicePathParamMatchRule,
    webserviceSingleRequestBeanRule,
    webserviceQueryParamBeanShapeRule,
    dtoFieldRequiresPropertyOrQueryParamRule,
    dtoEnumValueRequiresPropertyRule,
    dtoNoDuplicatePropertyNameRule,
    dbPrimaryKeyNoNotNullRule,
    cacheLoaderNoNullRule,
    noMethodLevelRequestDefaultRule,
    noPathParamBlankGuardRule,
    noSingleDocWriteInLoopRule,
    singleDocWriteInLoopCandidateRule,
    annotationOwnedValidationRule,
    annotationContractViolatingAssignmentRule,
    fullyQualifiedNamesRule,
    containerTypePostfixNamingRule,
    dtoPluralListOperationDriftRule,
    transactionCommitRequiredRule,
    transactionBeginTryWithResourcesRule,
    sqlMultiTableViaRepositoryRule,
    noNullSkipLimitRule,
    noMaxValueBatchLimitRule,
    noServiceRepositoryReachThroughRule,
    projectionViewNotRegisteredRule,
    upsertOnAutoIncrementEntityRule,
    sqlNoWildcardSelectRule,
    sqlNoSingleQuoteSqlRule,
    sqlPreferRepositoryPartialUpdateRule,
    sqlPreferDbStringUtilPlaceholderTextRule,
    sqlPreferDbStringUtilTableNameRule,
    preferEnumConverterNullableSameNameRule,
    noRedundantEnumConverterNullCheckRule,
    noEnumConverterNullableForNotNullRule,
    preferSameNameEnumConversionRule,
    noRedundantNullabilityOnProvenNotNullRule,
    preferNullUtilsNullLiftRule,
    preferCollectionUtilNullEmptyCheckRule,
    preferCollectionUtilSafeListRule,
    noInjectedFieldNullGuardRule,
    noRedundantBlankHelperRule,
    catchReturnNullRule,
    exceptionBranchReturnRule,
    repeatedDecodeInMethodRule,
    adjacentStreamMapRule,
    adjacentStreamFilterRule,
    multiStageStreamMapFilterRule,
    collectorsToListRule,
    streamIterateTerminalDropRule,
    noCollectionInInnerPackageRule,
    noValidationOnMongoIdRule,
    noBlankLineBetweenEnumConstantsRule,
    preferEntityOwnedEnumRule,
    CoreContractRules.resultWire,
    CoreContractRules.unpack,
    CoreContractRules.sentinel,
    CoreContractRules.identitySwitch,
    noJacksonAnnotationsRule,
    dtoForbidCrossDtoNestedTypeRule,
    topLevelTypeTwoConsumersRule,
    duplicateNestedTypeAcrossFilesRule,
    noRawJdkConcurrencyRule,
    loggerFieldShapeRule,
    managedOwnerNoStaticMethodRule,
    serviceOwnerNamingGrammarRule,
    privateHelperLocalityRule,
    orphanPrivateHelperRule,
    serviceCapabilityCohesionRule,
    preferCorengCollectionConstructorsRule,
    preferStringsFormatRule,
    trivialPrivateForwardingHelperRule,
    catchLogRethrowRule,
    boundaryExceptionExplicitErrorCodeRule,
    manualBlankCheckRule,
    noThreadSleepInTestsRule,
    schedulerLambdaJobRule,
    testModuleSchemaRule
  )

  def invoke(args: Array[String]): JavaLintResult < Async =
    invokeIn(args, Paths.get("").toAbsolutePath.normalize())

  def invokeIn(args: Array[String], root: Path): JavaLintResult < Async =
    ScanCliOptions.parse(args) match
      case Result.Success(options) =>
        scan(options, root).map {
          case Result.Success(report)     => JavaLintResult.Completed(report)
          case Result.Failure(incomplete) => JavaLintResult.Incomplete(incomplete)
          case Result.Panic(t)            => throw t
        }
      case Result.Failure(message) =>
        val lines = usageLines(message)
        if message == ScanCliOptions.helpRequestedMessage then JavaLintResult.Help(lines)
        else JavaLintResult.Usage(lines)
      case Result.Panic(t) =>
        throw t

  private def usageLines(message: String): List[String] =
    val head =
      if message == ScanCliOptions.helpRequestedMessage then Nil else List(message, "")
    head ++ List(
      "JavaLint -- module-aware local semantic Java lint",
      "",
      "Usage:",
      "  fbr-gates java-lint [--format human|json] [--module <gradle-module>] [--rules <id,...>] [--changed] <File.java> [<File2.java> ...]",
      "",
      "Each file's Gradle module is inferred from its path and semantic checks run per",
      "inferred module, so mixed-module batches are supported; files outside a recognized",
      "module are scanned ad-hoc. --module selects one module for the whole batch instead",
      "of inferring. --rules restricts the scan to the comma-separated rule ids below;",
      "rule aliases are accepted as well.",
      "",
      "--changed selects the files itself instead of naming them: staged and unstaged",
      "changes relative to HEAD plus non-ignored untracked files, deduplicated, keeping",
      "only existing .java files (committed changes are excluded; the baseline is HEAD).",
      "It cannot be combined with explicit file paths. An empty selection exits 0 without",
      "running any engine and reports 'no applicable .java files changed relative to HEAD'",
      "on stderr; a Git discovery or command failure fails closed with exit 3.",
      "",
      "Examples:",
      "  ./lint.sh java-lint <File.java>...",
      "  ./lint.sh java-lint --changed",
      "  ./lint.sh java-lint --module :backend:service <File.java>...",
      "  ./lint.sh java-lint --rules NO_SYSTEM_OUT <File.java>...",
      "",
      "Exit codes:",
      "  0  clean: no error-severity findings (warnings may still be reported), or help",
      "  1  error-severity findings or scan errors reported",
      "  2  usage or configuration error (for example, no files given)",
      "  3  engine unavailable (incomplete semantic execution)",
      "",
      "Available rules:"
    ) ++ rules.map(rule => s"  - ${rule.id.padTo(42, ' ')}${rule.description}").toList
  end usageLines

  private def scan(options: ScanCliOptions, root: Path): Result[List[String], ScanReport] < Async =
    for
      metadata <- Sync.defer(RepoMetadata.load(root))
      prepared <- prepareScan(options, root, metadata)
      result <-
        if prepared.incompleteSemanticExecution.nonEmpty then
          Sync.defer(Result.fail[List[String], ScanReport](prepared.incompleteSemanticExecution))
        else
          for
            syntaxResults <- runSyntaxPhase(prepared.syntaxFileScans, prepared.syntaxMaxWorkers)
            semanticResults <- runSemanticPhase(
              prepared.semanticModuleScans,
              prepared.semanticMaxWorkers,
              root,
              metadata
            )
          yield
            val findings = (syntaxResults.flatMap(_.findings) ++ semanticResults.flatMap(_.findings))
              .sortBy(finding => (finding.file, finding.line, finding.rule))
            val errors = prepared.errors ++ syntaxResults.flatMap(_.errors) ++ semanticResults.flatMap(_.errors)
            Result.succeed(ScanReport(findings, errors))
    yield result

  private final case class ScanInputs(
      errors: Seq[String],
      syntaxFileScans: Seq[PreparedFileScan],
      semanticFileScans: Seq[PreparedFileScan]
  )

  private def prepareScan(
      options: ScanCliOptions,
      root: Path,
      metadata: RepoMetadata
  ): PreparedScan < Async =
    Async.defer(collectScanInputs(options, root, metadata)).flatMap { inputs =>
      val modulePaths = inputs.semanticFileScans.map(_.context.module.path).filterNot(_ == adHocModuleName).distinct
      GradleClasspath.snapshot(root, metadata, modulePaths).map { snapshotOutcome =>
        assembleScan(inputs, snapshotOutcome, metadata)
      }
    }

  private def collectScanInputs(
      options: ScanCliOptions,
      root: Path,
      metadata: RepoMetadata
  ): ScanInputs =
    val selectedRules = rules.filter(rule => RuleFilter.accepts(rule.id, rule.aliases, options.normalizedRuleFilter))
    val syntaxRules   = selectedRules.filter(_.phase == JavaLintPhase.SyntaxOnly)
    val semanticRules = selectedRules.filter(_.phase == JavaLintPhase.Semantic)

    val errors = mutable.ListBuffer.empty[String]
    val contexts = options.filePaths
      .flatMap { rawFilePath =>
        val absolutePath = toAbsolutePath(root, rawFilePath)
        if !Files.exists(absolutePath) then
          errors += s"File not found: $rawFilePath"
          Absent
        else
          resolveModule(metadata, absolutePath, options.moduleOverride, root) match
            case Result.Success(module) =>
              Present(JavaLintContext(root, displayPath(root, absolutePath, rawFilePath), absolutePath, module))
            case Result.Failure(error) =>
              errors += error
              Absent
            case Result.Panic(t) => throw t
      }
      .sortBy(_.displayPath)

    val syntaxFileScans   = contexts.flatMap(context => prepareFileScan(context, syntaxRules))
    val semanticFileScans = contexts.flatMap(context => prepareFileScan(context, semanticRules))
    ScanInputs(errors.toList, syntaxFileScans, semanticFileScans)
  end collectScanInputs

  // java-lint resolves each file on its own, so it takes the module's widest compile classpath:
  // Gradle's test classpath already contains the main outputs and main dependencies.
  private def assembleScan(
      inputs: ScanInputs,
      snapshotOutcome: Result[String, ClasspathSnapshot],
      metadata: RepoMetadata
  ): PreparedScan =
    val incompleteSemanticExecution = mutable.ListBuffer.empty[String]
    val semanticModuleScans = snapshotOutcome match
      case Result.Failure(diagnostic) =>
        incompleteSemanticExecution += s"incomplete semantic execution: $diagnostic"
        Nil
      case Result.Panic(t) => throw t
      case Result.Success(snapshot) =>
        inputs.semanticFileScans
          .groupBy(_.context.module.path)
          .toSeq
          .sortBy(_._1)
          .map { case (modulePath, fileScans) =>
            val module    = fileScans.head.context.module
            val sourceSet = if modulePath == adHocModuleName then SourceSet.Main else SourceSet.Test
            SemanticModuleScan(
              module = module,
              fileScans = fileScans.sortBy(_.context.displayPath),
              sourceRoots = snapshot.sourcePath(modulePath, sourceSet).filter(Files.exists(_)),
              externalClasspath = snapshot.compilerClasspath(modulePath, sourceSet).getOrElse(Nil),
              dependents = snapshot.dependents(modulePath).flatMap(path => metadata.module(path).toChunk)
            )
          }

    val availableProcessors = math.max(1, Runtime.getRuntime.availableProcessors())
    PreparedScan(
      errors = inputs.errors,
      syntaxFileScans = inputs.syntaxFileScans,
      semanticModuleScans = semanticModuleScans,
      syntaxMaxWorkers = math.min(availableProcessors, math.max(1, inputs.syntaxFileScans.size)),
      semanticMaxWorkers = math.min(availableProcessors, math.max(1, semanticModuleScans.size)),
      incompleteSemanticExecution = incompleteSemanticExecution.toList
    )
  end assembleScan

  private def prepareFileScan(
      context: JavaLintContext,
      candidateRules: Seq[JavaLintRule]
  ): Maybe[PreparedFileScan] =
    val applicableRules = candidateRules.filter(_.applicable(context))
    Maybe.when(applicableRules.nonEmpty) {
      PreparedFileScan(
        context = context,
        rules = applicableRules,
        needs = applicableRules.flatMap(_.needs).toSet
      )
    }

  private def runSyntaxPhase(
      syntaxFileScans: Seq[PreparedFileScan],
      maxWorkers: Int
  ): Seq[FileScanResult] < Async =
    Async.foreach(syntaxFileScans, math.max(1, maxWorkers))(scanSyntaxFile).map(_.toList)

  private def runSemanticPhase(
      semanticModuleScans: Seq[SemanticModuleScan],
      maxWorkers: Int,
      root: Path,
      metadata: RepoMetadata
  ): Seq[FileScanResult] < Async =
    Async.foreach(semanticModuleScans, math.max(1, maxWorkers))(scanSemanticModule(root, metadata, _)).map(_.toList)

  private def scanSyntaxFile(fileScan: PreparedFileScan): FileScanResult < Sync =
    Sync.defer {
      val parser = buildSyntaxParser()
      parseCompilationUnit(parser, fileScan.context) match
        case Result.Success(compilationUnit) =>
          val fileIndex = buildFileIndex(compilationUnit, fileScan.needs)
          FileScanResult(scanRules(fileScan.context, fileScan.rules, fileIndex, Absent), Nil)
        case Result.Failure(error) =>
          FileScanResult(Nil, Seq(error))
        case Result.Panic(t) => throw t
    }

  private def scanSemanticModule(
      root: Path,
      metadata: RepoMetadata,
      moduleScan: SemanticModuleScan
  ): FileScanResult < Async =
    for
      env <- Sync.defer(buildSemanticEnv(moduleScan))
      provenanceEngine = new NonNullProvenanceEngine(env, root, moduleScan.dependents)
      fileResults <- Async.foreach(moduleScan.fileScans.toList, 1)(scanSemanticFile(env, provenanceEngine, _))
    yield fileResults.foldLeft(FileScanResult.empty)(_.combine(_))

  private def scanSemanticFile(
      env: ModuleSemanticEnv,
      provenanceEngine: NonNullProvenanceEngine,
      fileScan: PreparedFileScan
  ): FileScanResult < Sync =
    Sync.defer {
      parseCompilationUnit(env.parser, fileScan.context) match
        case Result.Success(compilationUnit) =>
          val fileIndex    = buildFileIndex(compilationUnit, fileScan.needs)
          val semanticMemo = new JavaLintSemanticMemo(provenanceEngine)
          FileScanResult(scanRules(fileScan.context, fileScan.rules, fileIndex, Present(semanticMemo)), Nil)
        case Result.Failure(error) =>
          FileScanResult(Nil, Seq(error))
        case Result.Panic(t) => throw t
    }

  private def scanRules(
      context: JavaLintContext,
      rules: Seq[JavaLintRule],
      fileIndex: JavaLintFileIndex,
      semanticMemoOpt: Maybe[JavaLintSemanticMemo]
  ): Seq[LintFinding] =
    rules.flatMap(rule => rule.scan(context, fileIndex, semanticMemoOpt))

  private def resolveModule(
      metadata: RepoMetadata,
      absolutePath: Path,
      moduleOverride: Maybe[String],
      root: Path
  ): Result[String, RepoModule] =
    moduleOverride match
      case Present(modulePath) =>
        metadata.module(modulePath) match
          case Present(module) => Result.succeed(module)
          case Absent          => Result.fail(s"Unknown Gradle module override: $modulePath")
      case Absent =>
        Result.succeed(metadata.inferModule(absolutePath).getOrElse(adHocModule(root)))

  private def buildSyntaxParser(): JavaParser =
    val configuration = new ParserConfiguration()
    configuration.setLanguageLevel(ParserConfiguration.LanguageLevel.BLEEDING_EDGE)
    new JavaParser(configuration)

  private def parseCompilationUnit(
      parser: JavaParser,
      context: JavaLintContext
  ): Result[String, CompilationUnit] =
    val parseResult = parser.parse(context.absolutePath)
    if parseResult.isSuccessful && parseResult.getResult.isPresent then Result.succeed(parseResult.getResult.get)
    else
      Result.fail(
        s"Unable to parse ${context.displayPath}: ${parseResult.getProblems.asScala.map(_.getVerboseMessage).mkString("; ")}"
      )

  private def buildSemanticEnv(moduleScan: SemanticModuleScan): ModuleSemanticEnv =
    val typeSolver = new CombinedTypeSolver()
    typeSolver.add(new ReflectionTypeSolver())

    moduleScan.sourceRoots.foreach { sourceRoot =>
      val _ = Result.catching[Throwable](typeSolver.add(new JavaParserTypeSolver(sourceRoot.toFile)))
    }

    moduleScan.externalClasspath.foreach { jarPath =>
      val _ = Result.catching[Throwable](typeSolver.add(new JarTypeSolver(jarPath)))
    }

    val configuration = new ParserConfiguration()
    configuration.setLanguageLevel(ParserConfiguration.LanguageLevel.BLEEDING_EDGE)
    configuration.setSymbolResolver(new JavaSymbolSolver(typeSolver))

    ModuleSemanticEnv(moduleScan.module, new JavaParser(configuration), typeSolver)

  private def buildFileIndex(
      compilationUnit: CompilationUnit,
      needs: Set[JavaLintAstNeed]
  ): JavaLintFileIndex =
    JavaLintFileIndex(
      compilationUnit = compilationUnit,
      methodCalls =
        if needs.contains(JavaLintAstNeed.MethodCalls) then
          compilationUnit.findAll(classOf[MethodCallExpr]).asScala.toSeq
        else Nil,
      methodDeclarations =
        if needs.contains(JavaLintAstNeed.MethodDeclarations) then
          compilationUnit.findAll(classOf[MethodDeclaration]).asScala.toSeq
        else Nil,
      fieldDeclarations =
        if needs.contains(JavaLintAstNeed.FieldDeclarations) then
          compilationUnit.findAll(classOf[FieldDeclaration]).asScala.toSeq
        else Nil,
      returnStatements =
        if needs.contains(JavaLintAstNeed.ReturnStatements) then
          compilationUnit.findAll(classOf[ReturnStmt]).asScala.toSeq
        else Nil,
      assignmentExpressions =
        if needs.contains(JavaLintAstNeed.Assignments) then compilationUnit.findAll(classOf[AssignExpr]).asScala.toSeq
        else Nil,
      packageName = currentPackageName(compilationUnit)
    )

  private def adHocModule(root: Path): RepoModule =
    RepoModule(adHocModuleName, root, ModuleSourceRoots.empty)

  private def toAbsolutePath(root: Path, rawFilePath: String): Path =
    val path = Paths.get(rawFilePath)
    if path.isAbsolute then path.normalize else root.resolve(path).normalize

  private def displayPath(root: Path, absolutePath: Path, rawFilePath: String): String =
    Result
      .catching[Throwable](root.relativize(absolutePath).toString)
      .toMaybe
      .filter(_.nonEmpty)
      .getOrElse(rawFilePath)

  private val deterministicSchemaStyleRule = JavaLintRule(
    id = "deterministic-schema-style",
    description = "Checks explicit schema names, scalar temporal schema fields and declaration layout",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations, JavaLintAstNeed.MethodDeclarations),
    scan = NamingPlacementRules.scanDeterministicSchemaStyle
  )

  private val noSystemOutRule = JavaLintRule(
    id = "NO_SYSTEM_OUT",
    description = "Detects System.out/System.err usage",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("no-system-out"),
    scan = OutputHygieneRules.scanNoSystemOut
  )

  private val thinServiceRelayRule = JavaLintRule(
    id = "shape-service-forbid-thin-service-relay",
    description =
      "Detects one-statement service wrappers that only rename-forward parameters to an injected dependency",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("THIN_SERVICE_RELAY", "thin_service_relay"),
    applicable = ServiceTopologyRules.thinServiceRelayApplicable,
    scan = ServiceTopologyRules.scanThinServiceRelay
  )

  private val noNarrativeClassJavadocRule = JavaLintRule(
    id = "no-narrative-class-javadoc",
    description = "Detects class Javadoc whose words only restate the class name",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("NO_NARRATIVE_CLASS_JAVADOC", "narrative_class_javadoc"),
    scan = NamingPlacementRules.scanNoNarrativeClassJavadoc
  )

  private val closedSetStringStateRule = JavaLintRule(
    id = "advisory-closed-set-string-state",
    description = "Detects a String value compared against a closed set of literals",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("CLOSED_SET_STRING_STATE", "closed_set_string_state"),
    scan = NamingPlacementRules.scanClosedSetStringState
  )

  private val trivialConverterWrapperRule = JavaLintRule(
    id = "shape-service-forbid-trivial-converter-wrapper",
    description = "Detects private converter wrapper helpers that only rename a direct Converter call",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("TRIVIAL_CONVERTER_WRAPPER", "trivial_converter_wrapper"),
    applicable = ServiceTopologyRules.trivialConverterWrapperApplicable,
    scan = ServiceTopologyRules.scanTrivialConverterWrapper
  )

  private val publicOrDomainNullReturnRule = JavaLintRule(
    id = "NO_PUBLIC_OR_DOMAIN_NULL_RETURN",
    description =
      "Flags `return null;` in public src/main methods and in domain code, except `*WebServiceImpl` classes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.ReturnStatements),
    aliases = Set("no-public-or-domain-null-return", "public_or_domain_null_return"),
    scan = NullabilityRules.scanPublicOrDomainNullReturn
  )

  private val dtoApiFieldNoRawArrayRule = JavaLintRule(
    id = "dto-api-field-no-raw-array",
    description = "Flags raw array fields in DTO/API-facing contract classes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = DtoContractRules.dtoApiFieldNoRawArrayApplicable,
    scan = DtoContractRules.scanDtoApiFieldNoRawArray
  )

  private val noDtoRecordContractRule = JavaLintRule(
    id = "no-dto-record-contract",
    description = "Flags Java records in DTO/API-facing contract modules",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.noDtoRecordContractApplicable,
    scan = DtoContractRules.scanNoDtoRecordContract
  )

  private val dtoRequestResponsePublicFieldsOnlyRule = JavaLintRule(
    id = "dto-request-response-public-fields-only",
    description = "Flags DTO/API contract private state and getter/setter methods",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations, JavaLintAstNeed.MethodDeclarations),
    applicable = DtoContractRules.dtoRequestResponsePublicFieldsOnlyApplicable,
    scan = DtoContractRules.scanDtoRequestResponsePublicFieldsOnly
  )

  private val dtoNoInlineDefaultForOptionalObjectRule = JavaLintRule(
    id = "dto-no-inline-default-for-optional-object",
    description = "Flags inline defaults for optional non-container DTO/API object fields",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = DtoContractRules.dtoNoInlineDefaultForOptionalObjectApplicable,
    scan = DtoContractRules.scanDtoNoInlineDefaultForOptionalObject
  )

  private val boBoundaryDtoSeparationRule = JavaLintRule(
    id = "bo-boundary-dto-separation",
    description = "Flags BO/non-BO webservice signatures that reuse the opposite boundary's request/response DTOs",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = DtoContractRules.boBoundaryDtoSeparationApplicable,
    scan = DtoContractRules.scanBoBoundaryDtoSeparation
  )

  private val webserviceExactlyOneHttpMethodRule = JavaLintRule(
    id = "webservice-exactly-one-http-method",
    description = "Flags WebService methods that do not have exactly one HTTP method annotation",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webserviceExactlyOneHttpMethodApplicable,
    scan = WebServiceContractRules.scanWebserviceExactlyOneHttpMethod
  )

  private val webserviceMethodRequiresPathRule = JavaLintRule(
    id = "webservice-method-requires-path",
    description = "Flags WebService methods without method-level @Path",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webserviceMethodRequiresPathApplicable,
    scan = WebServiceContractRules.scanWebserviceMethodRequiresPath
  )

  private val webservicePathParamMatchRule = JavaLintRule(
    id = "webservice-path-param-match",
    description = "Flags WebService @PathParam names that do not match method path variables",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webservicePathParamMatchApplicable,
    scan = WebServiceContractRules.scanWebservicePathParamMatch
  )

  private val webserviceSingleRequestBeanRule = JavaLintRule(
    id = "webservice-single-request-bean",
    description = "Flags WebService methods with more than one request bean parameter",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webserviceSingleRequestBeanApplicable,
    scan = WebServiceContractRules.scanWebserviceSingleRequestBean
  )

  private val webserviceQueryParamBeanShapeRule = JavaLintRule(
    id = "webservice-query-param-bean-shape",
    description = "Flags GET/DELETE request beans that do not use flat @QueryParam fields",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webserviceQueryParamBeanShapeApplicable,
    scan = WebServiceContractRules.scanWebserviceQueryParamBeanShape
  )

  private val dtoFieldRequiresPropertyOrQueryParamRule = JavaLintRule(
    id = "dto-field-requires-property-or-queryparam",
    description = "Flags DTO/API public fields without @Property or @QueryParam",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = DtoContractRules.dtoFieldRequiresPropertyOrQueryParamApplicable,
    scan = DtoContractRules.scanDtoFieldRequiresPropertyOrQueryParam
  )

  private val dtoEnumValueRequiresPropertyRule = JavaLintRule(
    id = "dto-enum-value-requires-property",
    description = "Flags API-facing enum constants without @Property",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.dtoEnumValueRequiresPropertyApplicable,
    scan = DtoContractRules.scanDtoEnumValueRequiresProperty
  )

  private val dtoNoDuplicatePropertyNameRule = JavaLintRule(
    id = "dto-no-duplicate-property-name",
    description = "Flags duplicate serialized @Property/@QueryParam names in DTO/API beans and enums",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = DtoContractRules.dtoNoDuplicatePropertyNameApplicable,
    scan = DtoContractRules.scanDtoNoDuplicatePropertyName
  )

  private val dbPrimaryKeyNoNotNullRule = JavaLintRule(
    id = "db-primary-key-no-not-null",
    description = "Flags @PrimaryKey fields that also carry @NotNull",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = NullabilityRules.dbPrimaryKeyNoNotNullApplicable,
    scan = NullabilityRules.scanDbPrimaryKeyNoNotNull
  )

  private val cacheLoaderNoNullRule = JavaLintRule(
    id = "cache-loader-no-null",
    description = "Flags Cache.get loaders that return null",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls, JavaLintAstNeed.FieldDeclarations),
    applicable = NullabilityRules.cacheLoaderNoNullApplicable,
    scan = NullabilityRules.scanCacheLoaderNoNull
  )

  private val annotationOwnedValidationRule = JavaLintRule(
    id = "no-annotation-owned-validation",
    description = "Flags service/web re-validation of request DTO fields already owned by annotations",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    aliases = Set(
      "NO_ANNOTATION_OWNED_VALIDATION",
      "annotation_owned_validation",
      "nested-annotation-owned-validation",
      "nested_annotation_owned_validation"
    ),
    scan = AnnotationContractRules.scanAnnotationOwnedValidation
  )

  private val annotationContractViolatingAssignmentRule = JavaLintRule(
    id = "no-annotation-contract-violating-assignment",
    description = "Flags obvious literal assignments that violate annotated DTO/domain/entity field contracts",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.Assignments),
    applicable = AnnotationContractRules.annotationContractViolatingAssignmentApplicable,
    scan = AnnotationContractRules.scanAnnotationContractViolatingAssignment
  )

  private val fullyQualifiedNamesRule = JavaLintRule(
    id = "no-fully-qualified-names-in-code",
    description = "Flags fully-qualified type and static owner usage in Java code nodes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = NamingPlacementRules.fullyQualifiedNamesApplicable,
    scan = NamingPlacementRules.scanFullyQualifiedNames
  )

  private val containerTypePostfixNamingRule = JavaLintRule(
    id = "container-type-postfix-naming",
    description =
      "Flags Optional/Map/collection locals, private fields and parameters whose names do not reflect container shape",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    applicable = NamingPlacementRules.containerTypePostfixNamingApplicable,
    scan = NamingPlacementRules.scanContainerTypePostfixNaming
  )

  private val dtoPluralListOperationDriftRule = JavaLintRule(
    id = "no-dto-plural-list-operation-drift",
    description = "Flags new interface list contracts that pluralize the resource noun",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = DtoContractRules.dtoPluralListOperationDriftApplicable,
    scan = DtoContractRules.scanDtoPluralListOperationDrift
  )

  private val transactionCommitRequiredRule = JavaLintRule(
    id = "transaction-commit-required",
    description = "Flags try-with-resources transactions from beginTransaction() that never commit",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = TransactionContractRules.transactionCommitRequiredApplicable,
    scan = TransactionContractRules.scanTransactionCommitRequired
  )

  private val transactionBeginTryWithResourcesRule = JavaLintRule(
    id = "transaction-begin-requires-try-with-resources",
    description = "Flags beginTransaction() calls that are not try-with-resources resources",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = TransactionContractRules.beginTransactionTryWithResourcesApplicable,
    scan = TransactionContractRules.scanBeginTransactionTryWithResources
  )

  private val sqlMultiTableViaRepositoryRule = JavaLintRule(
    id = "sql-multi-table-via-repository",
    description = "Flags multi-table/JOIN SQL passed to a Repository instead of Database",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlMultiTableViaRepositoryApplicable,
    scan = SqlPersistenceRules.scanSqlMultiTableViaRepository
  )

  private val noNullSkipLimitRule = JavaLintRule(
    id = "no-null-skip-limit",
    description = "Flags literal skip(null) and limit(null) pagination resets",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.noNullSkipLimitApplicable,
    scan = SqlPersistenceRules.scanNoNullSkipLimit
  )

  private val noMaxValueBatchLimitRule = JavaLintRule(
    id = "no-max-value-batch-limit",
    description = "Flags Integer.MAX_VALUE used as a batch/page limit argument or limit constant",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.FieldDeclarations),
    applicable = SqlPersistenceRules.noMaxValueBatchLimitApplicable,
    scan = SqlPersistenceRules.scanNoMaxValueBatchLimit
  )

  private val noServiceRepositoryReachThroughRule = JavaLintRule(
    id = "no-service-repository-reach-through",
    description = "Flags chained access through a service to its repository/collection storage member",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.noServiceRepositoryReachThroughApplicable,
    scan = SqlPersistenceRules.scanNoServiceRepositoryReachThrough
  )

  private val projectionViewNotRegisteredRule = JavaLintRule(
    id = "projection-view-not-registered",
    description = "Flags Database.select projection result classes with no db().view registration in the module App",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.projectionViewNotRegisteredApplicable,
    scan = SqlPersistenceRules.scanProjectionViewNotRegistered
  )

  private val upsertOnAutoIncrementEntityRule = JavaLintRule(
    id = "upsert-on-auto-increment-entity",
    description = "Flags Repository.upsert on entities whose @PrimaryKey has autoIncrement = true",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.upsertOnAutoIncrementEntityApplicable,
    scan = SqlPersistenceRules.scanUpsertOnAutoIncrementEntity
  )

  private val sqlNoWildcardSelectRule = JavaLintRule(
    id = "sql-no-wildcard-select",
    description = "Flags SELECT * inside SQL passed to Database/Repository call sites",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlNoWildcardSelectApplicable,
    scan = SqlPersistenceRules.scanSqlNoWildcardSelect
  )

  private val sqlNoSingleQuoteSqlRule = JavaLintRule(
    id = "sql-no-single-quote-sql",
    description = "Flags single quotes inside Java-owned SQL passed to Database/Repository call sites",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlNoSingleQuoteSqlApplicable,
    scan = SqlPersistenceRules.scanSqlNoSingleQuoteSql
  )

  private val sqlPreferDbStringUtilPlaceholderTextRule = JavaLintRule(
    id = "sql-prefer-dbstringutil-placeholder-text",
    description =
      "Flags SQL that embeds bind values (quoted-value placeholder text or concatenated values) instead of ? placeholders; manual parameterized IN text is allowed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlPreferDbStringUtilPlaceholderTextApplicable,
    scan = SqlPersistenceRules.scanSqlPreferDbStringUtilPlaceholderText
  )

  private val sqlPreferRepositoryPartialUpdateRule = JavaLintRule(
    id = "sql-prefer-repository-partial-update",
    description = "Flags simple database.execute UPDATE statements that should use Repository.partialUpdate",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlPreferRepositoryPartialUpdateApplicable,
    scan = SqlPersistenceRules.scanSqlPreferRepositoryPartialUpdate
  )

  private val sqlPreferDbStringUtilTableNameRule = JavaLintRule(
    id = "sql-prefer-dbstringutil-table-name",
    description = "Flags SQL construction that uses Entity.class.getAnnotation(Table.class).name() directly",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = SqlPersistenceRules.sqlPreferDbStringUtilTableNameApplicable,
    scan = SqlPersistenceRules.scanSqlPreferDbStringUtilTableName
  )

  private val preferEnumConverterNullableSameNameRule = JavaLintRule(
    id = "prefer-enumconverter-nullable-same-name",
    description = "Flags nullable same-name enum conversions that can use EnumConverter.valueOfNullable",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.preferEnumConverterNullableSameNameApplicable,
    scan = NullabilityRules.scanPreferEnumConverterNullableSameName
  )

  private val noRedundantEnumConverterNullCheckRule = JavaLintRule(
    id = "no-redundant-enumconverter-null-check",
    description = "Flags outer null checks around EnumConverter.valueOfNullable",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.noRedundantEnumConverterNullCheckApplicable,
    scan = NullabilityRules.scanNoRedundantEnumConverterNullCheck
  )

  private val noEnumConverterNullableForNotNullRule = JavaLintRule(
    id = "no-enumconverter-nullable-for-notnull",
    description = "Flags EnumConverter.valueOfNullable on values proven non-null from trusted @NotNull provenance",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    applicable = NullabilityRules.noEnumConverterNullableForNotNullApplicable,
    scan = NullabilityRules.scanNoEnumConverterNullableForNotNull
  )

  private val preferSameNameEnumConversionRule = JavaLintRule(
    id = "prefer-same-name-enum-conversion",
    description = "Flags exhaustive same-name enum identity switches reducible to direct same-name conversion",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.preferSameNameEnumConversionApplicable,
    scan = NullabilityRules.scanPreferSameNameEnumConversion
  )

  private val boMutationOperatorRequiredRule = JavaLintRule(
    id = "bo-mutation-operator-required",
    description =
      "Flags BO create/update/upsert request DTOs whose operator audit field is missing or lacks @NotNull/@NotBlank",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.boMutationOperatorRequiredApplicable,
    scan = DtoContractRules.scanBoMutationOperatorRequired
  )

  private val dtoNestedTypeMustBeStaticRule = JavaLintRule(
    id = "dto-nested-type-must-be-static",
    description = "Flags non-static nested DTO types inside request/response/view contract classes",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.dtoNestedTypeMustBeStaticApplicable,
    scan = DtoContractRules.scanDtoNestedTypeMustBeStatic
  )

  private val wireEnumViewSuffixRequiredRule = JavaLintRule(
    id = "wire-enum-view-suffix-required",
    description = "Flags top-level wire enums carrying @Property constants whose name does not end with View",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.wireEnumViewSuffixRequiredApplicable,
    scan = DtoContractRules.scanWireEnumViewSuffixRequired
  )

  private val noEnumDualContractAnnotationsRule = JavaLintRule(
    id = "no-enum-dual-contract-annotations",
    description = "Flags one enum class carrying both persisted and wire contract annotations",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = DtoContractRules.noEnumDualContractAnnotationsApplicable,
    scan = DtoContractRules.scanNoEnumDualContractAnnotations
  )

  private val dtoBooleanWrapperRequiredRule = JavaLintRule(
    id = "dto-boolean-wrapper-required",
    description = "Flags primitive boolean fields on contract DTOs; use the Boolean wrapper",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = DtoContractRules.dtoBooleanWrapperRequiredApplicable,
    scan = DtoContractRules.scanDtoBooleanWrapperRequired
  )

  private val webserviceVerbHttpMethodMatchRule = JavaLintRule(
    id = "webservice-verb-http-method-match",
    description =
      "Flags WebService methods whose verb (first camel word) is not annotated with an allowed CoreNG HTTP method: get GET, list GET/PUT, create POST, update PUT, delete POST/DELETE/PUT, search PUT, upsert PUT; other verbs unchecked",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = WebServiceContractRules.webserviceVerbHttpMethodMatchApplicable,
    scan = WebServiceContractRules.scanWebserviceVerbHttpMethodMatch
  )

  private val webserviceImplNamingRule = JavaLintRule(
    id = "webservice-impl-naming",
    description = "Flags single-WebService-interface implementations not named exactly <Interface>Impl",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = WebServiceContractRules.webserviceImplNamingApplicable,
    scan = WebServiceContractRules.scanWebserviceImplNaming
  )

  private val builderConverterClassShapeRule = JavaLintRule(
    id = "builder-converter-shape-mismatch",
    description =
      "Flags *Builder classes with no instance state/methods and *Converter classes with instance state, instance methods or DI",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = NamingPlacementRules.builderConverterClassShapeApplicable,
    scan = NamingPlacementRules.scanBuilderConverterClassShape
  )

  private val noRedundantEnumNameAccessorRule = JavaLintRule(
    id = "no-redundant-enum-name-accessor",
    description =
      "Flags enum value()/code() accessors that only return name() unless required by an implemented interface",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = NamingPlacementRules.noRedundantEnumNameAccessorApplicable,
    scan = NamingPlacementRules.scanNoRedundantEnumNameAccessor
  )

  private val injectFieldNameFromTypeRule = JavaLintRule(
    id = "inject-field-name-from-type",
    description = "Flags @Inject fields whose name does not derive from the full type name",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = NamingPlacementRules.injectFieldNameFromTypeApplicable,
    scan = NamingPlacementRules.scanInjectFieldNameFromType
  )

  private val noOptionalFieldOrParameterRule = JavaLintRule(
    id = "no-optional-field-or-parameter",
    description = "Flags Optional fields and parameters; Optional is return-only (suppression escape hatch)",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = NullabilityRules.noOptionalFieldOrParameterApplicable,
    scan = NullabilityRules.scanNoOptionalFieldOrParameter
  )

  private val noDefaultOnExhaustiveSwitchRule = JavaLintRule(
    id = "no-default-on-exhaustive-switch",
    description = "Flags default branches on switches exhaustively covering a closed enum/sealed type",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    applicable = NullabilityRules.noDefaultOnExhaustiveSwitchApplicable,
    scan = NullabilityRules.scanNoDefaultOnExhaustiveSwitch
  )

  private val enumValueOfNameTotalityRule = JavaLintRule(
    id = "enum-valueof-name-totality",
    description =
      "Flags Target.valueOf(source.name()) bridges whose source constants are not a name subset of the target",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    applicable = NullabilityRules.enumValueOfNameTotalityApplicable,
    scan = NullabilityRules.scanEnumValueOfNameTotality
  )

  private val noRedundantNullabilityOnProvenNotNullRule = JavaLintRule(
    id = "no-redundant-nullability-on-proven-notnull",
    description = "Flags null-sensitive operations on values proven non-null from trusted @NotNull provenance",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    applicable = NullabilityRules.noRedundantNullabilityOnProvenNotNullApplicable,
    scan = NullabilityRules.scanNoRedundantNullabilityOnProvenNotNull
  )

  private val preferNullUtilsNullLiftRule = JavaLintRule(
    id = "prefer-nullutils-null-lift",
    description = "Flags nullable single-transform lifts that can use NullUtils.orElseNull",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.preferNullUtilsNullLiftApplicable,
    scan = NullabilityRules.scanPreferNullUtilsNullLift
  )

  private val preferCollectionUtilNullEmptyCheckRule = JavaLintRule(
    id = "prefer-collectionutil-null-empty-check",
    description = "Flags standalone collection null/empty checks that can use CollectionUtil helpers",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.preferCollectionUtilNullEmptyCheckApplicable,
    scan = NullabilityRules.scanPreferCollectionUtilNullEmptyCheck
  )

  private val preferCollectionUtilSafeListRule = JavaLintRule(
    id = "prefer-collectionutil-safe-list",
    description = "Flags nullable list defaulting to List.of() that can use CollectionUtil.safeList",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.preferCollectionUtilSafeListApplicable,
    scan = NullabilityRules.scanPreferCollectionUtilSafeList
  )

  private val noInjectedFieldNullGuardRule = JavaLintRule(
    id = "no-injected-field-null-guard",
    description = "Flags null comparisons on @Inject fields, which are non-null by container contract",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.noInjectedFieldNullGuardApplicable,
    scan = NullabilityRules.scanNoInjectedFieldNullGuard
  )

  private val noRedundantBlankHelperRule = JavaLintRule(
    id = "no-redundant-blank-helper",
    description = "Flags private helpers whose single return duplicates core-ng Strings.isBlank",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.noRedundantBlankHelperApplicable,
    scan = NullabilityRules.scanNoRedundantBlankHelper
  )

  private val catchReturnNullRule = JavaLintRule(
    id = "catch-return-null",
    description =
      "Advisory: flags `return null;` inside a catch clause of a non-public method, steering to Optional or Result",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.catchReturnNullApplicable,
    scan = NullabilityRules.scanCatchReturnNull
  )

  private val exceptionBranchReturnRule = JavaLintRule(
    id = "exception-branch-return",
    description =
      "Advisory: flags catch blocks of a specific exception type whose only statement returns a fixed value",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.exceptionBranchReturnApplicable,
    scan = NullabilityRules.scanExceptionBranchReturn
  )

  private val repeatedDecodeInMethodRule = JavaLintRule(
    id = "repeated-decode-in-method",
    description =
      "Advisory: flags a second identical decode call within one method where no argument root was reassigned",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    applicable = NullabilityRules.repeatedDecodeInMethodApplicable,
    scan = NullabilityRules.scanRepeatedDecodeInMethod
  )

  private val adjacentStreamMapRule = JavaLintRule(
    id = "no-adjacent-stream-map",
    description = "Detects adjacent Stream.map stages, including helper-returned stream chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_ADJACENT_STREAM_MAP", "adjacent_stream_map"),
    scan = StreamCompositionRules.scanAdjacentStreamMap
  )

  private val adjacentStreamFilterRule = JavaLintRule(
    id = "no-adjacent-stream-filter",
    description = "Detects adjacent Stream.filter stages, including helper-returned stream chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_ADJACENT_STREAM_FILTER", "adjacent_stream_filter"),
    scan = StreamCompositionRules.scanAdjacentStreamFilter
  )

  private val multiStageStreamMapFilterRule = JavaLintRule(
    id = "no-multi-stage-stream-map-filter",
    description = "Detects three-or-more consecutive Stream map/filter stages, including mixed chains",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_MULTI_STAGE_STREAM_MAP_FILTER", "multi_stage_stream_map_filter"),
    scan = StreamCompositionRules.scanMultiStageStreamMapFilter
  )

  private val collectorsToListRule = JavaLintRule(
    id = "NO_COLLECTORS_TO_LIST",
    description = "Flags collect(Collectors.toList()) on stream pipelines and prefers toList()",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("no-collectors-to-list", "collectors_to_list"),
    scan = StreamCompositionRules.scanCollectorsToList
  )

  private val streamIterateTerminalDropRule = JavaLintRule(
    id = "stream-iterate-terminal-drop",
    description =
      "Advisory: flags 3-arg Stream.iterate folded with reduce/Gatherers.fold, steering to StreamUtil.iterateUntil",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodCalls),
    applicable = StreamCompositionRules.streamIterateTerminalDropApplicable,
    scan = StreamCompositionRules.scanStreamIterateTerminalDrop
  )

  private val noCollectionInInnerPackageRule = JavaLintRule(
    id = "no-collection-in-inner-package",
    description = "Flags @Collection entities placed in inner domain packages instead of domain.collection",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = NamingPlacementRules.noCollectionInInnerPackageApplicable,
    scan = NamingPlacementRules.scanNoCollectionInInnerPackage
  )

  private val noValidationOnMongoIdRule = JavaLintRule(
    id = "no-validation-on-mongo-id",
    description = "Flags owned validation annotations on the Mongo @Id field",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    applicable = NullabilityRules.noValidationOnMongoIdApplicable,
    scan = NullabilityRules.scanNoValidationOnMongoId
  )

  private val noBlankLineBetweenEnumConstantsRule = JavaLintRule(
    id = "no-blank-line-between-enum-constants",
    description = "Flags blank lines separating enum constants; the constant list must stay compact",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = NamingPlacementRules.noBlankLineBetweenEnumConstantsApplicable,
    scan = NamingPlacementRules.scanNoBlankLineBetweenEnumConstants
  )

  private val preferEntityOwnedEnumRule = JavaLintRule(
    id = "prefer-entity-owned-enum",
    description = "Advisory: flags top-level persisted enums with no owning entity field in their module family",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = TypeOwnershipRules.preferEntityOwnedEnumApplicable,
    scan = TypeOwnershipRules.scanPreferEntityOwnedEnum
  )

  private val noJacksonAnnotationsRule = JavaLintRule(
    id = "no-jackson-annotations",
    description =
      "Flags resolved Jackson annotation usage in business code outside mapper-configuration and adapter-boundary wire types",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    applicable = AnnotationContractRules.noJacksonAnnotationsApplicable,
    scan = AnnotationContractRules.scanNoJacksonAnnotations
  )

  private val dtoForbidCrossDtoNestedTypeRule = JavaLintRule(
    id = "dto-forbid-cross-dto-nested-type",
    description = "Flags interface DTO fields typed as another DTO's nested static class",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    aliases = Set("DTO_FORBID_CROSS_DTO_NESTED_TYPE", "cross_dto_nested_type"),
    applicable = DtoContractRules.dtoForbidCrossDtoNestedTypeApplicable,
    scan = DtoContractRules.scanDtoForbidCrossDtoNestedType
  )

  private val topLevelTypeTwoConsumersRule = JavaLintRule(
    id = "top-level-type-two-consumers",
    description = "Flags top-level enum/record/DTO declarations with fewer than 2 consuming files",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("TOP_LEVEL_TYPE_TWO_CONSUMERS", "premature_top_level_type"),
    applicable = TypeOwnershipRules.topLevelTypeTwoConsumersApplicable,
    scan = TypeOwnershipRules.scanTopLevelTypeTwoConsumers
  )

  private val duplicateNestedTypeAcrossFilesRule = JavaLintRule(
    id = "duplicate-nested-type-across-files",
    description =
      "Flags nested types whose normalized declaration is identical to a nested type in another file of the same layer",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("DUPLICATE_NESTED_TYPE_ACROSS_FILES", "nested_type_extraction"),
    applicable = TypeOwnershipRules.duplicateNestedTypeAcrossFilesApplicable,
    scan = TypeOwnershipRules.scanDuplicateNestedTypeAcrossFiles
  )

  private val noRawJdkConcurrencyRule = JavaLintRule(
    id = "no-raw-jdk-concurrency",
    description =
      "Flags raw JDK concurrency primitives that bypass core-ng Executor and lose ScopedValue ActionLogContext",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("NO_RAW_JDK_CONCURRENCY", "raw_jdk_concurrency"),
    applicable = NamingPlacementRules.noRawJdkConcurrencyApplicable,
    scan = NamingPlacementRules.scanNoRawJdkConcurrency
  )

  private val loggerFieldShapeRule = JavaLintRule(
    id = "logger-field-shape",
    description =
      "Flags Logger fields that are static in non-static-namespace owners, misnamed, or initialized with a foreign class literal",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.FieldDeclarations),
    aliases = Set("LOGGER_FIELD_SHAPE", "logger_shape"),
    applicable = NamingPlacementRules.loggerFieldShapeApplicable,
    scan = NamingPlacementRules.scanLoggerFieldShape
  )

  private val managedOwnerNoStaticMethodRule = JavaLintRule(
    id = "managed-owner-no-static-method",
    description =
      "Flags static methods declared by core-ng managed owners (classes with @Inject fields or explicit bind registration)",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("MANAGED_OWNER_NO_STATIC_METHOD", "managed_owner_no_static_method"),
    applicable = ServiceTopologyRules.managedOwnerNoStaticMethodApplicable,
    scan = ServiceTopologyRules.scanManagedOwnerNoStaticMethod
  )

  private val serviceOwnerNamingGrammarRule = JavaLintRule(
    id = "service-owner-naming-grammar",
    description =
      "Under service/** packages: managed owners must end with Service; static-only namespaces must never end with Service and must use an approved semantic postfix",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("SERVICE_OWNER_NAMING_GRAMMAR", "service_owner_naming_grammar"),
    applicable = NamingPlacementRules.serviceOwnerNamingGrammarApplicable,
    scan = NamingPlacementRules.scanServiceOwnerNamingGrammar
  )

  private val trivialPrivateForwardingHelperRule = JavaLintRule(
    id = "no-trivial-private-forwarding-helper",
    description =
      "Advisory: flags private helpers in *Service.java that only forward parameters to a non-injected, non-Converter receiver; helpers naming a semantic predicate, constraint or policy are allowed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("NO_TRIVIAL_PRIVATE_FORWARDING_HELPER", "trivial_private_forwarding_helper"),
    applicable = ServiceTopologyRules.trivialPrivateForwardingHelperApplicable,
    scan = ServiceTopologyRules.scanTrivialPrivateForwardingHelper
  )

  private val catchLogRethrowRule = JavaLintRule(
    id = "no-catch-log-rethrow",
    description =
      "Advisory: flags catch blocks that only log (without an error-code marker or per-call context) and rethrow the identical exception",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("NO_CATCH_LOG_RETHROW", "catch_log_rethrow"),
    applicable = NullabilityRules.catchLogRethrowApplicable,
    scan = NullabilityRules.scanCatchLogRethrow
  )

  private val boundaryExceptionExplicitErrorCodeRule = JavaLintRule(
    id = "boundary-exception-explicit-errorcode",
    description =
      "Flags 1-arg constructions of BadRequestException/NotFoundException/ConflictException/ForbiddenException, whose constructors silently default the error code",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("BOUNDARY_EXCEPTION_EXPLICIT_ERRORCODE", "boundary_exception_explicit_errorcode"),
    applicable = NullabilityRules.boundaryExceptionExplicitErrorCodeApplicable,
    scan = NullabilityRules.scanBoundaryExceptionExplicitErrorCode
  )

  private val manualBlankCheckRule = JavaLintRule(
    id = "prefer-strings-isblank",
    description =
      "Flags inline String/CharSequence null-or-isBlank checks that can use Strings.isBlank; null-or-isEmpty checks are never flagged (different predicate on whitespace-only text)",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("PREFER_STRINGS_ISBLANK", "manual_blank_check"),
    applicable = NullabilityRules.manualBlankCheckApplicable,
    scan = NullabilityRules.scanManualBlankCheck
  )

  private val noThreadSleepInTestsRule = JavaLintRule(
    id = "no-thread-sleep-in-tests",
    description =
      "Advisory: flags Thread.sleep in test paths used to synchronize assertions; deliberate race-window reproduction sleeps are allowed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("NO_THREAD_SLEEP_IN_TESTS", "thread_sleep_in_tests"),
    applicable = NamingPlacementRules.noThreadSleepInTestsApplicable,
    scan = NamingPlacementRules.scanNoThreadSleepInTests
  )

  private val schedulerLambdaJobRule = JavaLintRule(
    id = "scheduler-job-must-be-named-class",
    description =
      "Advisory: flags scheduler registrations (fixedRate/dailyAt/hourlyAt/weeklyAt/monthlyAt/trigger) whose Job argument is a lambda, method reference or anonymous class instead of bind(...Job.class)",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodCalls),
    aliases = Set("SCHEDULER_JOB_MUST_BE_NAMED_CLASS", "scheduler_lambda_job"),
    applicable = NamingPlacementRules.schedulerLambdaJobApplicable,
    scan = NamingPlacementRules.scanSchedulerLambdaJob
  )

  private val testModuleSchemaRule = JavaLintRule(
    id = "test-module-schema-initialization",
    description =
      "Advisory: flags DB-backed TestModule.initialize() implementations that use initDB() without initDB().createSchema(); non-DB test modules are allowed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set("TEST_MODULE_SCHEMA_INITIALIZATION", "testmodule_schema"),
    applicable = NamingPlacementRules.testModuleSchemaApplicable,
    scan = NamingPlacementRules.scanTestModuleSchemaInitialization
  )

  private val privateHelperLocalityRule = JavaLintRule(
    id = "private-helper-locality",
    description =
      "Flags exclusive private helpers separated from their owning entrypoint overload group by unrelated non-private methods",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("PRIVATE_HELPER_LOCALITY", "private_helper_locality"),
    applicable = ServiceTopologyRules.privateHelperLocalityApplicable,
    scan = ServiceTopologyRules.scanPrivateHelperLocality
  )

  private val orphanPrivateHelperRule = JavaLintRule(
    id = "orphan-private-helper",
    description = "Flags private methods with no resolved callers in the declaring class (dead-code candidates)",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("ORPHAN_PRIVATE_HELPER", "orphan_private_helper"),
    applicable = ServiceTopologyRules.orphanPrivateHelperApplicable,
    scan = ServiceTopologyRules.scanOrphanPrivateHelper
  )

  private val serviceCapabilityCohesionRule = JavaLintRule(
    id = "service-capability-cohesion",
    description =
      "Advisory: flags static-only namespaces and semantically shared models stranded directly under service/, and implementation-mechanics package buckets under service/, recommending a cohesive service/<capability>/ home without inventing the capability name",
    phase = JavaLintPhase.Semantic,
    needs = Set.empty,
    aliases = Set("SERVICE_CAPABILITY_COHESION", "service_capability_cohesion"),
    applicable = ServiceTopologyRules.serviceCapabilityCohesionApplicable,
    scan = ServiceTopologyRules.scanServiceCapabilityCohesion
  )

  private val preferCorengCollectionConstructorsRule = JavaLintRule(
    id = "prefer-coreng-collection-constructors",
    description = "Flags JDK collection constructors where core-ng Lists/Maps factory methods are prescribed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("PREFER_CORENG_COLLECTION_CONSTRUCTORS", "coreng_collections"),
    applicable = NamingPlacementRules.preferCorengCollectionConstructorsApplicable,
    scan = NamingPlacementRules.scanPreferCorengCollectionConstructors
  )

  private val preferStringsFormatRule = JavaLintRule(
    id = "prefer-strings-format",
    description = "Flags String.format where core-ng Strings.format (SLF4J-style {}) is prescribed",
    phase = JavaLintPhase.SyntaxOnly,
    needs = Set.empty,
    aliases = Set("PREFER_STRINGS_FORMAT", "strings_format"),
    applicable = NamingPlacementRules.preferStringsFormatApplicable,
    scan = NamingPlacementRules.scanPreferStringsFormat
  )

  private val noMethodLevelRequestDefaultRule = JavaLintRule(
    id = "no-method-level-request-default",
    description =
      "Flags service-side default coalescing on request bean fields where defaults belong on the DTO declaration",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.MethodCalls),
    aliases = Set(
      "NO_METHOD_LEVEL_REQUEST_DEFAULT",
      "no_method_level_request_default",
      "method_level_request_default"
    ),
    applicable = WebServiceContractRules.noMethodLevelRequestDefaultApplicable,
    scan = WebServiceContractRules.scanNoMethodLevelRequestDefault
  )

  private val noPathParamBlankGuardRule = JavaLintRule(
    id = "no-path-param-blank-guard",
    description = "Flags dead null/blank throw guards on route-bound path parameters",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations),
    aliases = Set(
      "NO_PATH_PARAM_BLANK_GUARD",
      "no_path_param_blank_guard",
      "path_param_blank_guard"
    ),
    applicable = WebServiceContractRules.noPathParamBlankGuardApplicable,
    scan = WebServiceContractRules.scanNoPathParamBlankGuard
  )

  private val noSingleDocWriteInLoopRule = JavaLintRule(
    id = "no-single-doc-write-in-loop",
    description =
      "Flags high-confidence local multi-document collection/repository writes executed per loop iteration instead of one batch operation",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.FieldDeclarations),
    aliases = Set(
      "NO_SINGLE_DOC_WRITE_IN_LOOP",
      "no_single_doc_write_in_loop",
      "single_doc_write_in_loop"
    ),
    applicable = SqlPersistenceRules.noSingleDocWriteInLoopApplicable,
    scan = SqlPersistenceRules.scanNoSingleDocWriteInLoop
  )

  private val singleDocWriteInLoopCandidateRule = JavaLintRule(
    id = "single-doc-write-in-loop-candidate",
    description =
      "Advisory inventory of loop-reachable singular collection/repository writes whose batching safety needs human review",
    phase = JavaLintPhase.Semantic,
    needs = Set(JavaLintAstNeed.MethodDeclarations, JavaLintAstNeed.FieldDeclarations),
    aliases = Set(
      "SINGLE_DOC_WRITE_IN_LOOP_CANDIDATE",
      "single_doc_write_in_loop_candidate"
    ),
    applicable = SqlPersistenceRules.singleDocWriteInLoopCandidateApplicable,
    scan = SqlPersistenceRules.scanSingleDocWriteInLoopCandidate
  )
end JavaLint
