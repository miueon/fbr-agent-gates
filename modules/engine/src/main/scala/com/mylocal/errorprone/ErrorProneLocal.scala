package com.mylocal.errorprone
import com.google.errorprone.ErrorProneJavaCompiler
import com.google.errorprone.bugpatterns.BugChecker
import com.google.errorprone.scanner.ScannerSupplier
import com.mylocal.tooling.{
  ExternalClasspathResolver,
  LintFinding,
  RepoMetadata,
  RepoModule,
  RuleFilter,
  ScanCliOptions,
  ScanReport
}
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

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
      |  fbr-gates error-prone [--format human|json] [--module <gradle-module>] [--rules <id,...>] <File.java> [<File2.java> ...]
      |
      |Run `fbr-gates error-prone --help` for the full guide and check catalog. One
      |Gradle module per invocation until mixed-module dispatch lands (issue 031).
      |""".stripMargin)
end ErrorProneLauncher

enum ErrorProneResult:
  case Help(lines: List[String])
  case Usage(lines: List[String])
  case Completed(report: ScanReport)
  case Incomplete(diagnostics: List[String])

object ErrorProneScan:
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

  def invoke(args: Array[String]): ErrorProneResult =
    ScanCliOptions.parse(args) match
      case Result.Success(options) =>
        scan(options) match
          case Result.Success(report)     => ErrorProneResult.Completed(report)
          case Result.Failure(incomplete) => ErrorProneResult.Incomplete(incomplete)
          case Result.Panic(t)            => throw t
      case Result.Failure(message) =>
        val lines = usageLines(message)
        if message == ScanCliOptions.helpRequestedMessage then ErrorProneResult.Help(lines)
        else ErrorProneResult.Usage(lines)
      case Result.Panic(t) =>
        throw t

  private def scan(options: ScanCliOptions): Result[List[String], ScanReport] =
    val root          = Paths.get("").toAbsolutePath.normalize
    val metadata      = RepoMetadata.load(root)
    val absoluteFiles = options.filePaths.map(path => toAbsolutePath(root, path))
    val missingFiles  = absoluteFiles.filterNot(Files.exists(_))
    if missingFiles.nonEmpty then
      Result.succeed(ScanReport(Nil, missingFiles.map(path => s"File not found: ${displayPath(root, path)}")))
    else
      resolveScanModule(metadata, absoluteFiles, options.moduleOverride) match
        case Result.Success(module) =>
          val selectedRules = ruleCatalog.filter(rule =>
            RuleFilter.accepts(rule.displayId, rule.aliases + rule.bugPatternName, options.normalizedRuleFilter)
          )

          if selectedRules.isEmpty then Result.succeed(ScanReport(Nil, Nil))
          else runCompiler(root, metadata, module, absoluteFiles, selectedRules)
        case Result.Failure(error) =>
          Result.succeed(ScanReport(Nil, List(error)))
        case Result.Panic(t) =>
          throw t
  end scan

  private def runCompiler(
      root: Path,
      metadata: RepoMetadata,
      module: RepoModule,
      absoluteFiles: Seq[Path],
      selectedRules: Seq[ErrorProneRuleDef]
  ): Result[List[String], ScanReport] =
    ExternalClasspathResolver.resolve(metadata.transitiveExternalDependencies(module.path)) match
      case Result.Success(externalClasspathEntries) =>
        Result.succeed(
          runCompilerWithClasspath(root, metadata, module, absoluteFiles, selectedRules, externalClasspathEntries)
        )
      case Result.Failure(diagnostic) =>
        Result.fail(List(s"incomplete semantic execution for module ${module.path}: $diagnostic"))
      case Result.Panic(t) =>
        throw t

  private def runCompilerWithClasspath(
      root: Path,
      metadata: RepoMetadata,
      module: RepoModule,
      absoluteFiles: Seq[Path],
      selectedRules: Seq[ErrorProneRuleDef],
      externalClasspathEntries: Seq[Path]
  ): ScanReport =
    val scannerSupplier = ScannerSupplier.fromBugCheckerClasses(selectedRules.map(_.checkerClass)*)
    val compiler        = new ErrorProneJavaCompiler(scannerSupplier)
    val diagnostics     = new DiagnosticCollector[JavaFileObject]()
    val fileManager     = compiler.getStandardFileManager(diagnostics, Locale.ENGLISH, StandardCharsets.UTF_8)
    val outputDirectory = Files.createTempDirectory("error-prone-local-classes")

    val sourcepathEntries  = metadata.transitiveSourceRoots(module.path).filter(Files.exists(_))
    val localOutputEntries = moduleAndDependencyOutputs(metadata, module.path)
    val classpathEntries   = (externalClasspathEntries ++ localOutputEntries).filter(Files.exists(_))

    val compilerOptions =
      baseCompilerOptions ++
        selectedRules.map(rule => s"-Xep:${rule.bugPatternName}:WARN") ++
        optionPair("-d", outputDirectory.toString) ++
        optionPair("-sourcepath", joinPath(sourcepathEntries)) ++
        optionPair("-classpath", joinPath(classpathEntries :+ Paths.get(System.getProperty("java.class.path"))))

    try
      val javaFiles = fileManager.getJavaFileObjectsFromFiles(absoluteFiles.map(_.toFile).asJava)
      val task = compiler.getTask(
        null,
        fileManager,
        diagnostics,
        compilerOptions.asJava,
        List.empty[String].asJava,
        javaFiles
      )
      task.call()
      val targetFileSet = absoluteFiles.map(_.normalize).toSet
      val rendered = diagnostics.getDiagnostics.asScala.toSeq
        .filter(shouldRender(_, targetFileSet))
        .map(renderDiagnostic(root, _, selectedRules))
      val findings = rendered
        .collect { case Result.Success(finding) => finding }
        .sortBy(finding => (finding.file, finding.line, finding.rule))
      val errors = rendered.collect { case Result.Failure(error) => error }
      ScanReport(findings, errors)
    finally
      fileManager.close()
      deleteRecursively(outputDirectory)
    end try
  end runCompilerWithClasspath

  private val baseCompilerOptions = Seq(
    "-XDcompilePolicy=simple",
    "--should-stop=ifError=FLOW",
    "-proc:none",
    "-XepDisableAllChecks"
  )

  private def optionPair(flag: String, value: String): Seq[String] =
    Maybe.when(value.nonEmpty)(Seq(flag, value)).getOrElse(Nil)

  private def joinPath(paths: Seq[Path]): String =
    paths.distinct.map(_.toString).mkString(File.pathSeparator)

  private def moduleAndDependencyOutputs(metadata: RepoMetadata, modulePath: String): Seq[Path] =
    (metadata.module(modulePath).toChunk ++ metadata.transitiveProjectDependencies(modulePath)).flatMap { repoModule =>
      Seq(
        repoModule.directory.resolve("build/classes/java/main"),
        repoModule.directory.resolve("build/resources/main")
      )
    }.distinct

  private def resolveScanModule(
      metadata: RepoMetadata,
      absoluteFiles: Seq[Path],
      moduleOverride: Maybe[String]
  ): Result[String, RepoModule] =
    moduleOverride match
      case Present(modulePath) =>
        metadata.module(modulePath).toResult(Result.fail(s"Unknown Gradle module override: $modulePath"))
      case Absent =>
        val inferredModules = absoluteFiles.flatMap(metadata.inferModule).distinct
        if inferredModules.isEmpty then
          Result.fail("Unable to infer a single owning module. Pass --module <gradle-module> for targeted scans.")
        else if inferredModules.size == 1 then Result.succeed(inferredModules.head)
        else
          Result.fail(
            s"Mixed-module input batch is not supported in v1. Group files by module or pass --module explicitly: ${inferredModules.map(_.path).mkString(", ")}"
          )

  private def usageLines(message: String): List[String] =
    val head =
      if message == ScanCliOptions.helpRequestedMessage then Nil else List(message, "")
    head ++ List(
      "ErrorProneScan -- module-aware local Error Prone runner",
      "",
      "Usage:",
      "  fbr-gates error-prone [--format human|json] [--module <gradle-module>] [--rules <id,...>] <File.java> [<File2.java> ...]",
      "",
      "The owning Gradle module is inferred from the files when --module is absent.",
      "",
      "Current limitation (issue 031): mixed-module batches are not supported yet;",
      "one invocation handles one module. Group files by module and run one invocation",
      "per module, or pass --module explicitly:",
      "  ./lint.sh error-prone --module :backend:service <files-of-that-module>...",
      "  ./lint.sh error-prone --module :backend:api <files-of-that-module>...",
      "",
      "Current limitation (issue 032): test source sets are not fully supported yet;",
      "the compile classpath covers main outputs, so test files may fail with",
      "unresolved-symbol compiler errors. Prefer production sources today.",
      "",
      "These checks report at warning severity, so warnings alone exit 0; exit 1 means",
      "scan or compiler errors (for example, a mixed-module batch).",
      "",
      "Exit codes:",
      "  0  scan completed without errors (warning findings may be reported), or help",
      "  1  scan or compiler errors reported",
      "  2  usage or configuration error (for example, no files given)",
      "  3  engine unavailable (incomplete semantic execution)",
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
      selectedRules: Seq[ErrorProneRuleDef]
  ): Result[String, LintFinding] =
    val sourcePath =
      Maybe(diagnostic.getSource).map(source => displayPath(root, Paths.get(source.toUri))).getOrElse("<unknown>")
    val lineNumber = diagnostic.getLineNumber
    val line       = if lineNumber > 0 then lineNumber.toInt else 0
    val lineSuffix = if lineNumber > 0 then s":$lineNumber" else ""
    val message    = diagnostic.getMessage(Locale.ENGLISH)
    Maybe.fromOption(selectedRules.find(rule => message.contains(rule.bugPatternName))) match
      case Present(rule) =>
        Result.succeed(
          LintFinding(
            file = sourcePath,
            line = line,
            rule = rule.displayId,
            message = message,
            severity = Severity.Warning
          )
        )
      case Absent =>
        Result.fail(s"$sourcePath$lineSuffix: $message")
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
