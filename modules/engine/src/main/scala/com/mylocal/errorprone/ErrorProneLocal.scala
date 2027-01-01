package com.mylocal.errorprone
import com.google.errorprone.ErrorProneJavaCompiler
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.scanner.ScannerSupplier
import com.mylocal.tooling.{
  ClasspathSnapshot,
  GradleClasspath,
  LintFinding,
  ModuleScanRequest,
  RepoMetadata,
  RepoModule,
  RuleFilter,
  ScanCliOptions,
  ScanReport,
  SourceSet
}
import fbrgates.rules.Severity
import kyo.*

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import javax.tools.{Diagnostic, DiagnosticCollector, JavaFileObject}
import scala.jdk.CollectionConverters.*

private final case class ErrorProneRuleDef(
    displayId: String,
    bugPatternName: String,
    aliases: Set[String],
    checkerClass: Class[? <: BugChecker],
    description: String
)

object ErrorProneLauncher:
  def main(args: Array[String]): Unit =
    println("""
      |Error Prone local semantic scan
      |
      |Usage:
      |  fbr-gates error-prone [--format human|json] [--module <gradle-module>] [--rules <id,...>] [--changed] <File.java> [<File2.java> ...]
      |
      |Run `fbr-gates error-prone --help` for the full guide and check catalog.
      |Mixed-module batches are partitioned by owning Gradle module and source set;
      |--module rejects files owned by a different module. --changed selects staged,
      |unstaged and untracked .java files vs HEAD instead of naming files.
      |""".stripMargin)
end ErrorProneLauncher

enum ErrorProneResult:
  case Help(lines: List[String])
  case Usage(lines: List[String])
  case Completed(report: ScanReport)
  case Incomplete(diagnostics: List[String])
  case PolicyRejected(error: ErrorProneChildPolicyError)

object ErrorProneScan:

  final case class ModuleScanGroup(sourceSet: SourceSet, request: ModuleScanRequest)

  final case class ModulePartition(groups: Seq[ModuleScanGroup], unresolvedFiles: Seq[Path])

  private val ruleCatalog = Seq(
    ErrorProneRuleDef(
      displayId = "NO_SYSTEM_OUT_IN_PRODUCTION",
      bugPatternName = "NO_SYSTEM_OUT_IN_PRODUCTION",
      aliases = Set("no-system-out"),
      checkerClass = classOf[NoSystemOutInProduction],
      description = "Detects System.out/System.err usage"
    ),
    ErrorProneRuleDef(
      displayId = "NO_IMPERATIVE_FOR_LOOPS",
      bugPatternName = "NO_IMPERATIVE_FOR_LOOPS",
      aliases = Set("no-imperative-for-loops"),
      checkerClass = classOf[NoImperativeForLoops],
      description = "Detects imperative for-loops"
    ),
    ErrorProneRuleDef(
      displayId = "no-parameter-mutation",
      bugPatternName = "NO_PARAMETER_MUTATION",
      aliases = Set("NO_PARAMETER_MUTATION", "parameter_mutation"),
      checkerClass = classOf[NoParameterMutation],
      description = "Flags parameter reassignment and mutator calls on parameter receivers"
    ),
    ErrorProneRuleDef(
      displayId = "no-boolean-flag-state",
      bugPatternName = "NO_BOOLEAN_FLAG_STATE",
      aliases = Set("NO_BOOLEAN_FLAG_STATE", "boolean_flag_state"),
      checkerClass = classOf[NoBooleanFlagState],
      description = "Flags mutable boolean locals used as control-flow state"
    ),
    ErrorProneRuleDef(
      displayId = "no-mutable-accumulator",
      bugPatternName = "NO_MUTABLE_ACCUMULATOR",
      aliases = Set("NO_MUTABLE_ACCUMULATOR", "mutable_accumulator"),
      checkerClass = classOf[NoMutableAccumulator],
      description = "Flags loop-built mutable accumulators consumed afterward"
    ),
    ErrorProneRuleDef(
      displayId = "no-production-recursion",
      bugPatternName = "NO_PRODUCTION_RECURSION",
      aliases = Set("NO_PRODUCTION_RECURSION", "production_recursion"),
      checkerClass = classOf[NoProductionRecursion],
      description = "Flags direct production recursion, tail recursion included"
    ),
    ErrorProneRuleDef(
      displayId = "no-misplaced-owned-exception",
      bugPatternName = "NO_MISPLACED_OWNED_EXCEPTION",
      aliases = Set("NO_MISPLACED_OWNED_EXCEPTION", "misplaced_owned_exception"),
      checkerClass = classOf[NoMisplacedOwnedException],
      description = "Flags owned exceptions declared outside an exception package"
    ),
    ErrorProneRuleDef(
      displayId = "no-owned-exception-without-errorcode",
      bugPatternName = "NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE",
      aliases = Set("NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE", "owned_exception_without_errorcode"),
      checkerClass = classOf[NoOwnedExceptionWithoutErrorCode],
      description = "Flags owned exceptions whose resolved hierarchy omits core-ng ErrorCode"
    ),
    ErrorProneRuleDef(
      displayId = "no-notnull-field-unassigned-before-validation",
      bugPatternName = "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
      aliases = Set(
        "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_VALIDATION",
        "notnull_field_unassigned_before_validation",
        "no-notnull-field-unassigned-before-publish",
        "NO_NOTNULL_FIELD_UNASSIGNED_BEFORE_PUBLISH"
      ),
      checkerClass = classOf[NoNotNullFieldUnassignedBeforeValidation],
      description =
        "Flags @NotNull fields reaching a core-ng validation boundary (publish/repository/mongo/webservice) unassigned"
    ),
    ErrorProneRuleDef(
      displayId = "no-mutation-only-local",
      bugPatternName = "NO_MUTATION_ONLY_LOCAL",
      aliases = Set("NO_MUTATION_ONLY_LOCAL", "mutation_only_local"),
      checkerClass = classOf[NoMutationOnlyLocal],
      description = "Flags freshly built locals whose only occurrences are discarded mutator calls"
    )
  )

  def invoke(args: Array[String])(using Frame): ErrorProneResult < Async =
    ScanCliOptions.parse(args) match
      case Result.Success(options) =>
        childPlan match
          case Result.Failure(error) => Sync.defer(ErrorProneResult.PolicyRejected(error))
          case Result.Success(plan) =>
            scan(options, plan).map {
              case Result.Success(report)     => ErrorProneResult.Completed(report)
              case Result.Failure(incomplete) => ErrorProneResult.Incomplete(incomplete)
              case Result.Panic(t)            => throw t
            }
      case Result.Failure(message) =>
        val lines = usageLines(message)
        if message == ScanCliOptions.helpRequestedMessage then Sync.defer(ErrorProneResult.Help(lines))
        else Sync.defer(ErrorProneResult.Usage(lines))
      case Result.Panic(t) =>
        throw t

  val catalogRuleIds: Set[String] = ruleCatalog.map(_.displayId).toSet

  private def childPlan: Result[ErrorProneChildPolicyError, ErrorProneChildPlan] =
    val encoded = java.lang.System.getenv(ErrorProneChildPolicy.environmentVariable)
    if encoded == null || encoded.trim.isEmpty then Result.fail(ErrorProneChildPolicyError.MissingPayload)
    else
      val decoded = Result
        .catching[Throwable](java.util.Base64.getDecoder.decode(encoded.trim))
        .toMaybe
        .map(bytes => new String(bytes, StandardCharsets.UTF_8))
      decoded match
        case Present(text) => ErrorProneChildPolicy.decode(text, catalogRuleIds)
        case Absent =>
          Result.fail(ErrorProneChildPolicyError.MalformedPayload("plan payload is not valid base64"))

  private def effectiveRules(plan: ErrorProneChildPlan, options: ScanCliOptions): List[ErrorProneRuleDef] =
    val byRuleId = plan.rules.map(rule => rule.ruleId -> rule).toMap
    ruleCatalog.filter { defn =>
      val child =
        Maybe.fromOption(byRuleId.get(defn.displayId)).orElse(Maybe.fromOption(byRuleId.get(defn.bugPatternName)))
      val enabled = child match
        case Present(c) => c.isEnabled
        case Absent     => false
      enabled && RuleFilter.accepts(defn.displayId, defn.aliases + defn.bugPatternName, options.normalizedRuleFilter)
    }.toList

  private def scan(
      options: ScanCliOptions,
      plan: ErrorProneChildPlan
  )(using Frame): Result[List[String], ScanReport] < Async =
    Async
      .defer {
        val root = Paths.get("").toAbsolutePath.normalize
        (root, RepoMetadata.load(root), options.filePaths.map(path => toAbsolutePath(root, path)))
      }
      .flatMap { case (root, metadata, absoluteFiles) =>
        val missingFiles = absoluteFiles.filterNot(Files.exists(_))
        if missingFiles.nonEmpty then
          Async.defer(
            Result.succeed(ScanReport(Nil, missingFiles.map(path => s"File not found: ${displayPath(root, path)}")))
          )
        else scanPartition(root, metadata, absoluteFiles, options, effectiveRules(plan, options))
      }

  private def scanPartition(
      root: Path,
      metadata: RepoMetadata,
      absoluteFiles: Seq[Path],
      options: ScanCliOptions,
      selectedRules: List[ErrorProneRuleDef]
  )(using Frame): Result[List[String], ScanReport] < Async =
    val _ = options
    if selectedRules.isEmpty then Async.defer(Result.succeed(ScanReport(Nil, Nil)))
    else
      partitionModules(metadata, absoluteFiles, options.moduleOverride) match
        case Result.Failure(errors) => Async.defer(Result.succeed(ScanReport(Nil, errors)))
        case Result.Panic(t)        => throw t
        case Result.Success(partition) =>
          val modulePaths = partition.groups.map(group => group.request.module.path).distinct
          GradleClasspath.snapshot(root, metadata, modulePaths).map { snapshotOutcome =>
            snapshotOutcome match
              case Result.Failure(diagnostic) =>
                Result.fail(List(s"incomplete semantic execution: $diagnostic"))
              case Result.Panic(t)          => throw t
              case Result.Success(snapshot) => compileGroups(root, partition, snapshot, selectedRules, childPlan)
          }
  end scanPartition

  private def compileGroups(
      root: Path,
      partition: ModulePartition,
      snapshot: ClasspathSnapshot,
      selectedRules: Seq[ErrorProneRuleDef],
      planResult: Result[ErrorProneChildPolicyError, ErrorProneChildPlan]
  ): Result[List[String], ScanReport] =
    val plan = planResult match
      case Result.Success(p) => p
      case Result.Failure(error) =>
        return Result.fail(List(s"${error.code}: ${error.message}"))
    partition.groups match
      case Seq(single) if partition.unresolvedFiles.isEmpty =>
        runCompiler(root, single, snapshot, selectedRules, plan)
      case _ =>
        val outcomes = partition.groups.map(group => group -> runCompiler(root, group, snapshot, selectedRules, plan))
        mergeGroupReports(root, partition, outcomes)

  private def runCompiler(
      root: Path,
      group: ModuleScanGroup,
      snapshot: ClasspathSnapshot,
      selectedRules: Seq[ErrorProneRuleDef],
      plan: ErrorProneChildPlan
  ): Result[List[String], ScanReport] =
    val module    = group.request.module
    val sourceSet = group.sourceSet
    snapshot.compilerClasspath(module.path, sourceSet) match
      case Absent =>
        Result.fail(
          List(
            s"Gradle reported no ${sourceSet.render} compile classpath for module ${module.path}; refusing an inferred classpath"
          )
        )
      case Present(externalClasspathEntries) =>
        Result.succeed(
          runCompilerWithClasspath(root, group, snapshot, selectedRules, externalClasspathEntries, plan)
        )
  end runCompiler

  private def runCompilerWithClasspath(
      root: Path,
      group: ModuleScanGroup,
      snapshot: ClasspathSnapshot,
      selectedRules: Seq[ErrorProneRuleDef],
      externalClasspathEntries: Seq[Path],
      plan: ErrorProneChildPlan
  ): ScanReport =
    ErrorProneSemanticKey.clearRecordedExceptionTypes()
    val module          = group.request.module
    val sourceSet       = group.sourceSet
    val scannerSupplier = ScannerSupplier.fromBugCheckerClasses(selectedRules.map(_.checkerClass)*)
    val compiler        = new ErrorProneJavaCompiler(scannerSupplier)
    val diagnostics     = new DiagnosticCollector[JavaFileObject]()
    val fileManager     = compiler.getStandardFileManager(diagnostics, Locale.ENGLISH, StandardCharsets.UTF_8)
    val outputDirectory = Files.createTempDirectory("error-prone-local-classes")
    // javac falls back to its own default classpath when -classpath is absent or empty, which would
    // leak this tool's runtime jars into target compilation, so an isolated empty directory is always supplied.
    val isolatedDirectory = Files.createTempDirectory("error-prone-isolated-classpath")

    val sourcepathEntries = snapshot.sourcePath(module.path, sourceSet).filter(Files.exists(_))
    val sourcepathTarget  = if sourcepathEntries.isEmpty then Seq(isolatedDirectory) else sourcepathEntries
    val classpathTarget =
      if externalClasspathEntries.isEmpty then Seq(isolatedDirectory) else externalClasspathEntries

    val compilerOptions =
      baseCompilerOptions ++
        selectedRules.map(rule => s"-Xep:${rule.bugPatternName}:WARN") ++
        diagnosticCapOptions ++
        Seq(
          "-d",
          outputDirectory.toString,
          "-sourcepath",
          joinPath(sourcepathTarget),
          "-classpath",
          joinPath(classpathTarget)
        )

    try
      val javaFiles = fileManager.getJavaFileObjectsFromFiles(group.request.files.map(_.toFile).asJava)
      val task = compiler.getTask(
        null,
        fileManager,
        diagnostics,
        compilerOptions.asJava,
        List.empty[String].asJava,
        javaFiles
      )
      val compileSucceeded = task.call()
      val targetFileSet    = group.request.files.map(_.normalize).toSet
      val rendered = diagnostics.getDiagnostics.asScala.toSeq
        .filter(shouldRender(_, targetFileSet))
        .map(renderDiagnostic(root, _, selectedRules, plan.rules.map(r => r.ruleId -> r).toMap, module.path))
      val findings = rendered
        .collect { case Result.Success(finding) if !finding.isSuppressed => finding }
        .sortBy(finding => (finding.file, finding.line, finding.rule))
      // Issue 063: a javac task that failed with ERROR diagnostics is a true compile failure
      // for the group. A task that succeeded while emitting WARNING/MANDATORY_WARNING
      // diagnostics (e.g. inexact-varargs warnings) keeps the group green: warnings stay
      // visible as findings/diagnostics and never fail the module group.
      val errorKindDiagnostics = diagnostics.getDiagnostics.asScala.toSeq
        .filter(_.getKind == Diagnostic.Kind.ERROR)
      val renderedErrors = rendered.collect { case Result.Failure(error) => error }
      val taskFailureErrors =
        if compileSucceeded || errorKindDiagnostics.isEmpty then Nil
        else
          // Error-kind diagnostics on a failed task are the group failure; the rendered
          // target-file failures already carry their messages, so only a task failure with
          // no rendered target error needs a summary line.
          if renderedErrors.nonEmpty then Nil
          else
            List(
              s"compilation failed for the group with ${errorKindDiagnostics.size} error(s): " +
                errorKindDiagnostics.map(diagnostic => diagnostic.getMessage(Locale.ENGLISH)).mkString("; ")
            )
      val errors = renderedErrors ++ taskFailureErrors
      ScanReport(findings, errors)
    finally
      fileManager.close()
      deleteRecursively(outputDirectory)
      deleteRecursively(isolatedDirectory)
    end try
  end runCompilerWithClasspath

  private val baseCompilerOptions = Seq(
    "-XDcompilePolicy=simple",
    "-proc:none",
    "-XepDisableAllChecks"
  )

  // javac caps collected diagnostics at 100 warnings and 100 errors by default; raise both so a
  // large module group does not silently lose later checkers' findings.
  private val diagnosticCapOptions = Seq("-Xmaxerrs", "100000", "-Xmaxwarns", "100000")

  private def joinPath(paths: Seq[Path]): String =
    paths.distinct.map(_.toString).mkString(File.pathSeparator)

  def partitionModules(
      metadata: RepoMetadata,
      absoluteFiles: Seq[Path],
      moduleOverride: Maybe[String]
  ): Result[List[String], ModulePartition] =
    moduleOverride match
      case Present(rawModulePath) =>
        val modulePath = RepoMetadata.normalizeModulePath(rawModulePath)
        metadata.module(modulePath) match
          case Absent =>
            Result.fail(List(s"Unknown Gradle module override: $modulePath"))
          case Present(module) =>
            val mismatches = absoluteFiles.flatMap { file =>
              metadata.inferModule(file) match
                case Present(actual) if actual.path != module.path =>
                  Present(
                    s"Module ownership mismatch: --module ${module.path} does not own ${displayPath(metadata.root, file)} (owned by ${actual.path}); omit --module for mixed-module batches or group files by owning module"
                  )
                case _ => Absent
            }
            if mismatches.nonEmpty then Result.fail(mismatches.toList)
            else Result.succeed(ModulePartition(groupBySourceSet(module, absoluteFiles), Nil))
      case Absent =>
        val grouped = absoluteFiles.foldLeft((Map.empty[RepoModule, Seq[Path]], Seq.empty[Path])) {
          case ((groups, unresolved), file) =>
            metadata.inferModule(file) match
              case Present(module) => (groups.updated(module, groups.getOrElse(module, Nil) :+ file), unresolved)
              case Absent          => (groups, unresolved :+ file)
        }
        val groups = grouped._1.toSeq.sortBy(_._1.path).flatMap { case (module, files) =>
          groupBySourceSet(module, files)
        }
        Result.succeed(ModulePartition(groups, grouped._2))
  end partitionModules

  // A file outside every modeled source root belongs to no Gradle source set we can name,
  // so it compiles against the production classpath instead of being dropped from the batch.
  private def groupBySourceSet(module: RepoModule, files: Seq[Path]): Seq[ModuleScanGroup] =
    val grouped = files.foldLeft(Map.empty[SourceSet, Seq[Path]]) { (groups, file) =>
      val sourceSet = module.sourceRoots.classify(file) match
        case Present(sourceSet) => sourceSet
        case Absent             => SourceSet.Main
      groups.updated(sourceSet, groups.getOrElse(sourceSet, Nil) :+ file)
    }
    SourceSet.ordered.flatMap(sourceSet =>
      grouped.get(sourceSet).map(files => ModuleScanGroup(sourceSet, ModuleScanRequest(module, files)))
    )
  end groupBySourceSet

  def mergeGroupReports(
      root: Path,
      partition: ModulePartition,
      outcomes: Seq[(ModuleScanGroup, Result[List[String], ScanReport])]
  ): Result[List[String], ScanReport] =
    val unresolvedErrors =
      if partition.unresolvedFiles.isEmpty then Nil
      else
        List(
          s"Unresolved module ownership for file(s): ${partition.unresolvedFiles.map(file => displayPath(root, file)).mkString(", ")}. Pass --module <gradle-module> for targeted scans."
        )
    val findings = outcomes
      .flatMap { case (_, outcome) =>
        outcome match
          case Result.Success(report) => report.findings
          case _                      => Nil
      }
      .sortBy(finding => (finding.file, finding.line, finding.rule))
    val groupErrors = outcomes.flatMap { case (group, outcome) =>
      outcome match
        case Result.Success(report) =>
          report.errors.map(error =>
            s"Failed module group ${group.request.module.path}:${group.sourceSet.render}: $error"
          )
        case Result.Failure(diagnostics) => diagnostics
        case Result.Panic(t)             => throw t
    }
    val hasGroupFailure = outcomes.exists((_, outcome) =>
      outcome match
        case Result.Failure(_) => true
        case _                 => false
    )
    if hasGroupFailure then Result.fail(unresolvedErrors ++ groupErrors)
    else Result.succeed(ScanReport(findings, unresolvedErrors ++ groupErrors))
  end mergeGroupReports

  private def usageLines(message: String): List[String] =
    val head =
      if message == ScanCliOptions.helpRequestedMessage then Nil else List(message, "")
    head ++ List(
      "ErrorProneScan -- module-aware local Error Prone runner",
      "",
      "Usage:",
      "  fbr-gates error-prone [--format human|json] [--module <gradle-module>] [--rules <id,...>] [--changed] <File.java> [<File2.java> ...]",
      "",
      "The owning Gradle module is inferred from the files when --module is absent.",
      "",
      "Without --module, mixed-module batches are supported: each file's owning",
      "Gradle module and source set is inferred, files are partitioned by module and",
      "source set, each group is analyzed with its own resolved compile classpath and",
      "findings are merged. Unresolved owners and failed groups are reported by name",
      "and fail the scan; they are never silently skipped.",
      "",
      "Production and test sources are compiled as separate Gradle source-set groups.",
      "Test files use the module's resolved test compileClasspath, which carries the",
      "main outputs plus the test dependencies and their versions; production files",
      "keep the main compileClasspath. Gradle is the only classpath authority: a",
      "repository without a Gradle wrapper or binary is a standalone fixture with no",
      "external classpath, and a failed Gradle resolution fails the scan closed",
      "(exit 3) instead of substituting an inferred classpath. Files outside a modeled",
      "source root compile against the production classpath.",
      "",
      "Pass --module <gradle-module> only for files owned by that module: it",
      "rejects inputs owned by a different module, naming expected vs actual",
      "owner. Files outside every known module take the --module you pass:",
      "  ./lint.sh error-prone <mixed-module-files>...",
      "  ./lint.sh error-prone --module :backend:service <files-of-that-module>...",
      "",
      "--changed selects the files itself instead of naming them: staged and unstaged",
      "changes relative to HEAD plus non-ignored untracked files, deduplicated, keeping",
      "only existing .java files (committed changes are excluded; the baseline is HEAD).",
      "It cannot be combined with explicit file paths. An empty selection exits 0 without",
      "running any engine and reports 'no applicable .java files changed relative to HEAD'",
      "on stderr; a Git discovery or command failure fails closed with exit 3:",
      "  ./lint.sh error-prone --changed",
      "",
      "These checks report at warning severity, so warnings alone exit 0; exit 1 means",
      "scan or compiler errors (for example, unresolved ownership or a failed group).",
      "",
      "Exit codes:",
      "  0  scan completed without errors (warning findings may be reported), or help",
      "  1  scan or compiler errors reported",
      "  2  usage or configuration error (for example, no files given)",
      "  3  engine or classpath unavailable (incomplete semantic execution)",
      "",
      "Available rules:"
    ) ++ ruleCatalog.map(rule => s"  - ${rule.displayId.padTo(32, ' ')}${rule.description}").toList
  end usageLines

  private def shouldRender(diagnostic: Diagnostic[? <: JavaFileObject], targetFiles: Set[Path]): Boolean =
    val isTargetFile =
      Maybe(diagnostic.getSource).exists(source => targetFiles.contains(Paths.get(source.toUri).normalize))
    isTargetFile && (
      diagnostic.getKind == Diagnostic.Kind.ERROR ||
        diagnostic.getKind == Diagnostic.Kind.WARNING ||
        diagnostic.getKind == Diagnostic.Kind.MANDATORY_WARNING
    )

  private def renderDiagnostic(
      root: Path,
      diagnostic: Diagnostic[? <: JavaFileObject],
      selectedRules: Seq[ErrorProneRuleDef],
      childRules: Map[String, ErrorProneChildRule],
      modulePath: String = ""
  ): Result[String, LintFinding] =
    val sourcePath =
      Maybe(diagnostic.getSource).map(source => displayPath(root, Paths.get(source.toUri))).getOrElse("<unknown>")
    val lineNumber = diagnostic.getLineNumber
    val line       = if lineNumber > 0 then lineNumber.toInt else 0
    val lineSuffix = if lineNumber > 0 then s":$lineNumber" else ""
    val message    = diagnostic.getMessage(Locale.ENGLISH)
    Maybe.fromOption(selectedRules.find(rule => message.contains(rule.bugPatternName))) match
      case Present(rule) =>
        val child =
          Maybe.fromOption(childRules.get(rule.displayId)).orElse(Maybe.fromOption(childRules.get(rule.bugPatternName)))
        val severity = child match
          case Present(c) => c.severity
          case Absent     => Severity.Warning
        val enabled = child match
          case Present(c) => c.isEnabled
          case Absent     => false
        val scoped = child match
          case Present(c) => ErrorProneChildPolicy.inScope(c, sourcePath)
          case Absent     => false
        val identity =
          if rule.displayId == ErrorProneSemanticKey.placementRuleId || rule.displayId == ErrorProneSemanticKey.errorCodeRuleId
          then
            Maybe(diagnostic.getSource).flatMap(src =>
              ErrorProneSemanticKey.exceptionIdentityFor(rule.displayId, modulePath, Paths.get(src.toUri))
            )
          else
            Maybe(diagnostic.getSource).flatMap(src =>
              ErrorProneSemanticKey.identityFor(rule.displayId, modulePath, Paths.get(src.toUri), line)
            )
        if !enabled || !scoped then
          Result.succeed(
            LintFinding(
              file = sourcePath,
              line = line,
              rule = rule.displayId,
              message = message,
              severity = severity,
              module = modulePath,
              isSuppressed = true
            )
          )
        else if diagnostic.getKind == Diagnostic.Kind.ERROR && severity == Severity.Warning then
          Result.succeed(
            LintFinding(
              file = sourcePath,
              line = line,
              rule = rule.displayId,
              message = message,
              severity = Severity.Warning,
              semanticIdentity = identity
            )
          )
        else
          Result.succeed(
            LintFinding(
              file = sourcePath,
              line = line,
              rule = rule.displayId,
              message = message,
              severity = severity,
              module = modulePath,
              semanticIdentity = identity
            )
          )
        end if
      case Absent =>
        // Issue 063: diagnostics that do not match a selected rule are raw compiler
        // output. Warning/MANDATORY_WARNING kinds (e.g. inexact-varargs warnings) render
        // as warning-severity findings so they stay visible without failing the module
        // group; ERROR kinds stay errors and block completeness.
        if diagnostic.getKind == Diagnostic.Kind.ERROR then Result.fail(s"$sourcePath$lineSuffix: $message")
        else
          Result.succeed(
            LintFinding(
              file = sourcePath,
              line = line,
              rule = "compiler-warning",
              message = message,
              severity = Severity.Warning,
              module = modulePath
            )
          )
    end match
  end renderDiagnostic

  private def toAbsolutePath(root: Path, rawFilePath: String): Path =
    val path = Paths.get(rawFilePath)
    if path.isAbsolute then path.normalize else root.resolve(path).normalize

  private def displayPath(root: Path, absolutePath: Path): String =
    Result
      .catching[Throwable](root.relativize(absolutePath).toString)
      .toMaybe
      .filter(_.nonEmpty)
      .getOrElse(absolutePath.toString)

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try
        stream
          .iterator()
          .asScala
          .toSeq
          .sortBy(_.toString.length)
          .reverse
          .foreach(Files.deleteIfExists)
      finally stream.close()
end ErrorProneScan
