package fbrgates.cli
import caseapp.core.parser.Parser
import fbrgates.rules.{EngineId, RuleLedger}
import kyo.*

import java.nio.file.{Path, Paths}

final case class AllArgs(
    format: FormatOption,
    files: List[String],
    rules: Maybe[Set[String]],
    module: Maybe[String],
    changed: Boolean
)

final case class AllOptions(
    format: String = "human",
    @caseapp.ExtraName("rule") rules: List[String] = Nil,
    module: String = "",
    changed: Boolean = false
)

object AllCommand:

  val engineOrder: List[EngineId] = List(EngineId.AstGrep, EngineId.JavaLint, EngineId.ErrorProne)

  val traceEnvironmentVariable: String = "FBR_GATES_TRACE_ENGINES"

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates all [--format human|json] [--rules <id,...>] [--changed] [--module <gradle-module>] <files>...",
      "Runs ast-grep, java-lint and error-prone over the same files (at least one file is",
      "required), merges and de-duplicates their findings, prints them one per line (plus",
      "a count line in human format), and exits with the strongest engine exit code",
      "(3 engine unavailable, then 2 usage, then 1 findings, then 0 clean). --module is",
      "forwarded to java-lint and error-prone only; shape has no module concept.",
      "",
      "The error-prone part supports mixed-module batches: without",
      "--module, files are partitioned by owning Gradle module and source set, analyzed",
      "per group and merged. Unresolved files and failed module groups are reported by",
      "name and fail that part while the other engines still report. --module rejects",
      "files owned by a different module than the one passed:",
      "  ./lint.sh all <mixed-module-files>...",
      "  ./lint.sh all --module :backend:service <files-of-that-module>...",
      "",
      "Production and test files compile as separate Gradle source-set groups: test files",
      "use Gradle's resolved test compileClasspath (main outputs plus test dependencies and",
      "their versions) and production files keep the main compileClasspath. Gradle is the",
      "only classpath authority and a failed resolution fails that part closed (exit 3).",
      "",
      "--changed selects the files itself instead of naming them: staged and unstaged",
      "changes relative to HEAD plus non-ignored untracked files, deduplicated, keeping",
      "only existing .java files (committed changes are excluded; the baseline is HEAD).",
      "It cannot be combined with explicit file paths. An empty selection exits 0",
      "without running any engine and reports 'no applicable .java files changed",
      "relative to HEAD' on stderr; a Git discovery or command failure fails closed",
      "with exit 3 on stderr.",
      "",
      "Examples:",
      "  ./lint.sh all <files>...",
      "  bash lint.sh all --changed",
      "  ./lint.sh all --format json --rules no-while-loop,NO_SYSTEM_OUT <files>...",
      ""
    ) ++ CliArgs.exitCodeLines

  def parseArgs(args: List[String]): Result[CliOutcome, AllArgs] =
    if CliParsing.containsHelpToken(args) then Result.fail(CliArgs.helpOutcome(usageLines))
    else
      CliParsing.parse(args, Parser[AllOptions]).flatMap { (options, files) =>
        CliArgs.parseFormatValue(options.format).flatMap { format =>
          if options.changed && files.nonEmpty then Result.fail(ChangedFileSelector.conflictOutcome)
          else if files.isEmpty && !options.changed then
            Result.fail(CliArgs.usageOutcome("all requires at least one file"))
          else
            Result.succeed(
              AllArgs(
                format,
                files,
                if options.rules.isEmpty then Absent else Present(options.rules.flatMap(CliArgs.ruleIds).toSet),
                if options.module.isEmpty then Absent else Present(options.module),
                options.changed
              )
            )
        }
      }

  def run(args: List[String])(using Frame): CliOutcome < Async =
    parseArgs(args) match
      case Result.Failure(outcome) => Sync.defer(outcome)
      case Result.Success(allArgs) => execute(allArgs)

  private def traceLines(using Frame): List[String] < Sync =
    System.env[String](traceEnvironmentVariable).map { value =>
      value
        .filter(_.trim.nonEmpty)
        .fold(Nil)(_ => engineOrder.map(engine => s"fbr-gates trace: engine-run ${engine.render}"))
    }

  private def ledgerDefectOutcome: Maybe[CliOutcome] =
    RuleLedger.packagedRows() match
      case Absent =>
        Present(
          CliOutcome(
            ExitCodes.EngineUnavailable,
            Nil,
            List(s"fbr-gates: packaged rule ledger resource ${RuleLedger.resourcePath} is missing; engine unavailable")
          )
        )
      case Present(rows) =>
        val defects = RuleLedger.validateRows(rows) ++ RuleLedger.duplicateLiveDefects(rows)
        if defects.isEmpty then Absent
        else Present(CliOutcome(ExitCodes.Usage, Nil, defects))

  private def relativizeFindingPath(finding: Finding, invocationDir: Path, repoRoot: Path): Finding =
    if invocationDir == repoRoot then finding
    else
      val raw      = Paths.get(finding.file)
      val absolute = if raw.isAbsolute then raw.normalize() else invocationDir.resolve(raw).normalize()
      if absolute.startsWith(repoRoot) then
        finding.copy(file = repoRoot.relativize(absolute).toString.replace('\\', '/'))
      else finding

  private def execute(allArgs: AllArgs)(using Frame): CliOutcome < Async =
    ledgerDefectOutcome match
      case Present(outcome) => Sync.defer(outcome)
      case Absent =>
        for
          invocationDir <- Sync.defer(Paths.get("").toAbsolutePath.normalize())
          outcome <- Sync.defer(ScanPipeline.resolve(invocationDir)).flatMap {
            case Result.Failure(error) => Sync.defer(ScanPipeline.failureOutcome(error))
            case Result.Success(resolved) =>
              if allArgs.changed then executeChanged(allArgs, invocationDir, resolved)
              else runEngines(allArgs, invocationDir, Absent, resolved)
          }
        yield outcome

  private def executeChanged(
      allArgs: AllArgs,
      invocationDir: Path,
      resolved: ResolvedPipeline
  )(using Frame): CliOutcome < Async =
    ChangedFileSelector.select(invocationDir).flatMap {
      case Result.Failure(outcome) => Sync.defer(outcome)
      case Result.Success(selected) =>
        if selected.files.isEmpty then Sync.defer(ChangedFileSelector.emptyOutcome)
        else
          runEngines(
            allArgs.copy(files = selected.files, changed = false),
            invocationDir,
            Present(selected.repoRoot),
            resolved
          )
    }

  private def runEngines(
      allArgs: AllArgs,
      invocationDir: Path,
      changedRoot: Maybe[Path],
      resolved: ResolvedPipeline
  )(using
      Frame
  ): CliOutcome < Async =
    val moduleRulesTail =
      allArgs.module.map(module => List("--module", module)).getOrElse(Nil) ++
        allArgs.rules.map(rules => List("--rules", rules.toList.sorted.mkString(","))).getOrElse(Nil)
    val shapeFiles = changedRoot match
      case Present(root) => allArgs.files.map(file => root.resolve(file).toString)
      case Absent        => allArgs.files
    val shapeArgs = ShapeArgs(allArgs.format, shapeFiles, allArgs.rules.getOrElse(Set.empty), changed = false)
    val repoRoot = changedRoot match
      case Present(root) => root
      case Absent        => RepoDiscovery.findRepoRoot(invocationDir)
    for
      shapeResult    <- EngineScanner.scanShape(shapeArgs, resolved.plan)
      javaLintResult <- EngineScanner.scanJavaLint(moduleRulesTail ++ allArgs.files, changedRoot, resolved.plan)
      errorProneResult <-
        EngineScanner.scanErrorProne(
          moduleRulesTail ++ allArgs.files,
          changedRoot.map(root => kyo.Path(root.toString)),
          resolved.plan
        )
      trace <- traceLines
    yield mergeOutcome(
      allArgs,
      invocationDir,
      repoRoot,
      shapeResult,
      javaLintResult,
      errorProneResult,
      trace,
      changedRoot,
      resolved
    )
    end for
  end runEngines

  private def mergeOutcome(
      allArgs: AllArgs,
      invocationDir: Path,
      repoRoot: Path,
      shapeResult: EngineScanResult,
      javaLintResult: EngineScanResult,
      errorProneResult: EngineScanResult,
      trace: List[String],
      changedRoot: Maybe[Path],
      resolved: ResolvedPipeline
  ): CliOutcome =
    val results   = List(shapeResult, javaLintResult, errorProneResult)
    val mergedRaw = results.flatMap(_.findings)
    val merged = FindingPipeline.sort(
      FindingPipeline.dedupe(
        mergedRaw.map(finding =>
          changedRoot match
            case Present(_) => finding
            case Absent     => relativizeFindingPath(finding, invocationDir, repoRoot)
        )
      )
    )
    val retained = ScanPipeline.retainedIdentities(merged, resolved.baseline)
    val rendered = ScanPipeline.renderFindings(merged, allArgs.format, retained)
    val summary =
      if allArgs.format == FormatOption.Json then Nil
      else List(if merged.size == 1 then "1 finding" else s"${merged.size} findings")
    CliOutcome(
      ScanPipeline.aggregateExit(results, resolved.baseline),
      rendered ++ summary,
      trace ++ results.flatMap(_.diagnostics)
    )
  end mergeOutcome
end AllCommand
