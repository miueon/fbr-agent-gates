package fbrgates.cli

import fbrgates.rules.{
  CensusCompleteness,
  IdentitySet,
  RatchetComparison,
  RatchetLedgerCodec,
  SemanticIdentity,
  Severity
}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}

enum PipelineResolveError derives CanEqual:
  case Policy(error: ProjectPolicyError)
  case Ledger(file: Path, message: String)

  def render: String = this match
    case PipelineResolveError.Policy(error) =>
      error.render
    case PipelineResolveError.Ledger(file, message) =>
      s"fbr-gates: invalid project ledger in $file: $message"

final case class ResolvedPipeline(plan: ProjectPlan, baseline: IdentitySet, repoRoot: Path)

/** Shared CLI integration for standalone and aggregate scans (issue 050): resolve the project plan and the read-only
  * project ledger exactly once per invocation, then derive every exit code and every retained/new marking from the
  * completed engine results through this single owner. Ordinary scans never write the ledger; persistence workflows
  * belong to issue 051.
  */
object ScanPipeline:

  val projectLedgerFileName: String = ".fbr-gates.project-ledger"

  def resolve(start: Path): Result[PipelineResolveError, ResolvedPipeline] =
    ProjectPolicy.resolve(start) match
      case Result.Failure(error) =>
        Result.fail(PipelineResolveError.Policy(error))
      case Result.Success(plan) =>
        val repoRoot = plan.configFile match
          case Present(file) => file.getParent
          case Absent        => RepoDiscovery.findRepoRoot(start)
        loadBaseline(repoRoot).map { baseline =>
          ResolvedPipeline(plan, baseline, repoRoot)
        }
    end match

  def loadBaseline(repoRoot: Path): Result[PipelineResolveError, IdentitySet] =
    val file = repoRoot.resolve(projectLedgerFileName)
    if Files.isRegularFile(file) then
      try
        val text = Files.readString(file)
        RatchetLedgerCodec.decode(text) match
          case Result.Success(set) =>
            Result.succeed(set)
          case Result.Failure(error) =>
            Result.fail(PipelineResolveError.Ledger(file, error.message))
      catch
        case readError: java.io.IOException =>
          Result.fail(
            PipelineResolveError.Ledger(
              file,
              s"could not be read: ${Maybe(readError.getMessage).getOrElse(readError.getClass.getSimpleName)}"
            )
          )
    else Result.succeed(IdentitySet.empty)
  end loadBaseline

  def failureOutcome(error: PipelineResolveError): CliOutcome =
    CliOutcome(ExitCodes.Usage, Nil, List(error.render))

  def retainedIdentities(findings: List[Finding], baseline: IdentitySet): Set[SemanticIdentity] =
    val current = IdentitySet.withSorted(findings.flatMap(_.semanticIdentity.toList).distinct)
    RatchetComparison.compare(current, baseline, CensusCompleteness.Incomplete).retained.toSet

  def retainedFinding(finding: Finding, retained: Set[SemanticIdentity]): Boolean =
    finding.semanticIdentity match
      case Present(identity) => retained.contains(identity)
      case Absent            => false

  def completedExit(findings: List[Finding], exitFloor: Int, retained: Set[SemanticIdentity]): Int =
    val errorFindings = findings.filter(_.severity == Severity.Error)
    if exitFloor == ExitCodes.Usage then ExitCodes.Usage
    else if errorFindings.exists(finding => !retainedFinding(finding, retained)) then ExitCodes.FindingsAtError
    else if errorFindings.nonEmpty then ExitCodes.Clean
    else if exitFloor == ExitCodes.FindingsAtError then ExitCodes.FindingsAtError
    else ExitCodes.Clean

  def contribution(result: EngineScanResult, retained: Set[SemanticIdentity]): Int = result.outcomeClass match
    case ScanOutcomeClass.Completed         => completedExit(result.findings, result.exitFloor, retained)
    case ScanOutcomeClass.Usage             => ExitCodes.Usage
    case ScanOutcomeClass.EngineUnavailable => ExitCodes.EngineUnavailable
    case ScanOutcomeClass.Help              => ExitCodes.Clean

  def aggregateExit(results: List[EngineScanResult], baseline: IdentitySet): Int =
    if results.isEmpty then ExitCodes.Clean
    else
      val retained = retainedIdentities(results.flatMap(_.findings), baseline)
      ExitPrecedence.worst(results.map(result => contribution(result, retained)))

  def renderFindings(
      findings: List[Finding],
      format: FormatOption,
      retained: Set[SemanticIdentity]
  ): List[String] =
    findings.map { finding =>
      val isRetained = retainedFinding(finding, retained)
      if format == FormatOption.Json then ReportRender.json(finding, isRetained)
      else ReportRender.human(finding, isRetained)
    }

  def outcomeFor(result: EngineScanResult, format: FormatOption, baseline: IdentitySet): CliOutcome =
    result.outcomeClass match
      case ScanOutcomeClass.Help =>
        CliOutcome(ExitCodes.Clean, result.diagnostics, Nil)
      case ScanOutcomeClass.Usage =>
        CliOutcome(ExitCodes.Usage, Nil, result.diagnostics)
      case ScanOutcomeClass.EngineUnavailable =>
        CliOutcome(ExitCodes.EngineUnavailable, Nil, result.diagnostics)
      case ScanOutcomeClass.Completed =>
        val retained = retainedIdentities(result.findings, baseline)
        CliOutcome(
          contribution(result, retained),
          renderFindings(result.findings, format, retained),
          result.diagnostics
        )
end ScanPipeline
