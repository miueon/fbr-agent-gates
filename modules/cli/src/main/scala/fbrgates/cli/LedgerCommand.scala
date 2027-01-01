package fbrgates.cli

import com.mylocal.tooling.RepoMetadata
import fbrgates.rules.{EngineId, IdentitySet, KeyCapability, RatchetLedgerCodec, SemanticIdentity}
import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, Path, StandardCopyOption}

enum LedgerWriteError derives CanEqual:
  case Io(path: Path, message: String)
  case RoundTrip(path: Path)

  def render: String = this match
    case LedgerWriteError.Io(path, message) =>
      s"fbr-gates: could not write ledger $path atomically: $message"
    case LedgerWriteError.RoundTrip(path) =>
      s"fbr-gates: proposed ledger bytes for $path do not round-trip; refusing to write"

final case class CensusAssessment(
    isComplete: Boolean,
    reasons: List[String],
    censusIdentities: IdentitySet,
    unenrollable: List[SemanticIdentity],
    gated: List[SemanticIdentity]
)

object CensusAssessment:

  def assess(
      results: List[(EngineId, EngineScanResult)],
      plan: ProjectPlan,
      baselinePresent: Boolean,
      baseline: IdentitySet,
      capabilities: Map[(EngineId, String), KeyCapability]
  ): CensusAssessment =
    assess(results, plan, baselinePresent, baseline, capabilities, Nil)

  /** Enrollment allowlist (issue 063): with no terms every stable census identity stays enrollable (the pre-063
    * behavior); with terms an identity enrolls only when some term matches its engine, rule and, when the term carries
    * a subcheck, its `subcheck` component exactly. Excluded identities are simply outside enrollment scope - they never
    * become gated or unenrollable completeness reasons.
    */
  def assess(
      results: List[(EngineId, EngineScanResult)],
      plan: ProjectPlan,
      baselinePresent: Boolean,
      baseline: IdentitySet,
      capabilities: Map[(EngineId, String), KeyCapability],
      enrollTerms: List[EnrollTerm]
  ): CensusAssessment =
    val reasons = scala.collection.mutable.ListBuffer.empty[String]
    results.foreach { case (engine, result) =>
      result.outcomeClass match
        case ScanOutcomeClass.Completed => ()
        case ScanOutcomeClass.Usage =>
          reasons += s"engine ${engine.render} ended in usage instead of completing"
        case ScanOutcomeClass.EngineUnavailable =>
          reasons += s"engine ${engine.render} did not complete (unavailable)"
        case ScanOutcomeClass.Help =>
          reasons += s"engine ${engine.render} ended in help instead of completing"
      val errorLines = result.diagnostics.filter(isBlockingErrorDiagnostic)
      if errorLines.nonEmpty then
        reasons += s"engine ${engine.render} reported ${errorLines.size} error diagnostic(s), first: ${errorLines.head}"
    }
    val identities = results.flatMap(_._2.findings).flatMap(_.semanticIdentity.toList).distinct
    def hasStableCapability(identity: SemanticIdentity): Boolean =
      Maybe.fromOption(capabilities.get((identity.engine, identity.ruleId))) match
        case Present(KeyCapability.Stable) => true
        case _                             => false
    val gated = identities.filter(identity => identity.engine == EngineId.ErrorProne && !hasStableCapability(identity))
    val unenrollable = identities.filterNot(gated.contains).filter(identity => !hasStableCapability(identity))
    if unenrollable.nonEmpty then
      reasons += s"${unenrollable.size} provider identit(ies) have no stable capability registration and cannot be enrolled"
    if baselinePresent then
      val uncovered = baseline.entries.filter { entry =>
        Maybe.fromOption(plan.rules.get((entry.engine, entry.ruleId))) match
          case Present(resolved) => !resolved.isEnabled
          case Absent            => true
      }
      if uncovered.nonEmpty then
        reasons += s"policy coverage changed since baseline: ${uncovered.size} baseline entr(ies) belong to disabled or unknown rules and cannot be judged resolved"
    CensusAssessment(
      isComplete = reasons.isEmpty,
      reasons = reasons.toList,
      censusIdentities = IdentitySet.withSorted(
        identities
          .filterNot(gated.contains)
          .filterNot(unenrollable.contains)
          .filter(identity => enrollTerms.isEmpty || enrollTerms.exists(_.matches(identity)))
      ),
      unenrollable = unenrollable,
      gated = gated
    )
  end assess

  /** Issue 063 ruling: only error-kind diagnostics block completeness. Warning-kind diagnostics stay visible in the
    * diagnostics list but never fail a census.
    */
  def isBlockingErrorDiagnostic(diagnostic: String): Boolean =
    diagnostic.startsWith("error:")
end CensusAssessment

final case class LedgerDiff(
    added: List[SemanticIdentity],
    removed: List[SemanticIdentity],
    retained: List[SemanticIdentity]
)

enum VerifyVerdict derives CanEqual:
  case Passed
  case Violations(additions: List[SemanticIdentity], stale: List[SemanticIdentity])

object LedgerProposal:

  /** With an existing baseline the default proposal is prune-only (`baseline ∩ census`). The explicit `enrollNew` arm
    * admits census identities matching `enrollTerms` as additions; it is reachable only through
    * `ledger apply --enroll-new`, never through the read-only census preview.
    */
  def proposal(
      baselinePresent: Boolean,
      baseline: IdentitySet,
      census: IdentitySet,
      enrollNew: Boolean = false,
      enrollTerms: List[EnrollTerm] = Nil
  ): IdentitySet =
    if !baselinePresent then census
    else if enrollNew then
      val retained = baseline.entries.filter(census.entries.contains)
      val additions =
        census.entries.filter(id => !baseline.entries.contains(id) && enrollTerms.exists(_.matches(id)))
      IdentitySet.withSorted(retained ++ additions)
    else IdentitySet.withSorted(baseline.entries.filter(census.entries.contains))

  def diff(baseline: IdentitySet, census: IdentitySet, proposal: IdentitySet): LedgerDiff =
    LedgerDiff(
      added = proposal.entries.filterNot(baseline.entries.contains),
      removed = baseline.entries.filterNot(proposal.entries.contains),
      retained = baseline.entries.filter(census.entries.contains)
    )

  def verify(current: IdentitySet, prior: IdentitySet, census: IdentitySet): VerifyVerdict =
    val additions = current.entries.filterNot(prior.entries.contains)
    val stale     = current.entries.filterNot(census.entries.contains)
    if additions.isEmpty && stale.isEmpty then VerifyVerdict.Passed
    else VerifyVerdict.Violations(additions, stale)
end LedgerProposal

object LedgerWriter:

  def writeAtomically(path: Path, expected: IdentitySet, bytes: Array[Byte]): Result[LedgerWriteError, Unit] =
    RatchetLedgerCodec.decode(new String(bytes, StandardCharsets.UTF_8)) match
      case Result.Success(set) if set == expected =>
        moveAtomically(path, bytes)
      case _ =>
        Result.fail(LedgerWriteError.RoundTrip(path))

  private def moveAtomically(path: Path, bytes: Array[Byte]): Result[LedgerWriteError, Unit] =
    val temporary =
      path.resolveSibling(s"${path.getFileName}.tmp-${ProcessHandle.current.pid()}-${java.util.UUID.randomUUID()}")
    var failure: Maybe[LedgerWriteError] = Absent
    try
      Files.write(temporary, bytes)
      try Files.move(temporary, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      catch
        case _: AtomicMoveNotSupportedException =>
          Files.move(temporary, path, StandardCopyOption.REPLACE_EXISTING)
    catch
      case ioError: java.io.IOException =>
        failure = Present(
          LedgerWriteError.Io(path, Maybe(ioError.getMessage).getOrElse(ioError.getClass.getSimpleName))
        )
    finally
      try Files.deleteIfExists(temporary)
      catch case _: java.io.IOException => ()
    failure match
      case Present(error) => Result.fail(error)
      case Absent         => Result.succeed(())
  end moveAtomically
end LedgerWriter

object LedgerScope:

  val excludedDirectoryNames: Set[String] =
    Set(".git", ".bleep", ".bsp", ".gradle", "target", "build", "dist", "node_modules")

  val rootOnlyExcludedDirectoryNames: Set[String] =
    Set("buildSrc")

  def walk(root: Path): List[Path] =
    val stream = Files.walk(root)
    try
      val files    = scala.collection.mutable.ListBuffer.empty[Path]
      val iterator = stream.iterator()
      while iterator.hasNext do
        val candidate = iterator.next()
        if Files.isRegularFile(candidate) && candidate.getFileName.toString.endsWith(".java") && !isExcluded(
            root,
            candidate
          )
        then files += candidate.normalize()
      files.toList.sortBy(_.toString)
    finally stream.close()

  def isExcludedPublic(root: Path, path: Path): Boolean = isExcluded(root, path)

  private def isExcluded(root: Path, path: Path): Boolean =
    val relative = root.relativize(path)
    val rootSegment = relative.getNameCount > 0 &&
      rootOnlyExcludedDirectoryNames.contains(relative.getName(0).toString)
    var excluded = rootSegment
    var index    = 0
    while index < relative.getNameCount && !excluded do
      if excludedDirectoryNames.contains(relative.getName(index).toString) then excluded = true
      index += 1
    excluded
end LedgerScope

enum LedgerScopeError derives CanEqual:
  case UnresolvedModules(root: Path)

  def render: String = this match
    case UnresolvedModules(root) =>
      s"ledger census scope failed closed: no registered Gradle modules resolved from settings under $root; " +
        "census requires registered module source roots, never a silent whole-tree walk"
end LedgerScopeError

object RegisteredSourceScope:

  def walk(metadata: RepoMetadata): Result[LedgerScopeError, List[Path]] =
    if metadata.modules.isEmpty then Result.fail(LedgerScopeError.UnresolvedModules(metadata.root))
    else
      val roots = metadata.modules.values.toSeq
        .flatMap(module => module.sourceRoots.all)
        .map(root => root.normalize)
        .sortBy(_.toString)
      val files = scala.collection.mutable.ListBuffer.empty[Path]
      roots.foreach { sourceRoot =>
        val stream = Files.walk(sourceRoot)
        try
          val iterator = stream.iterator()
          while iterator.hasNext do
            val candidate = iterator.next()
            if Files.isRegularFile(candidate) && candidate.getFileName.toString.endsWith(".java") &&
              !LedgerScope.isExcludedPublic(metadata.root, candidate)
            then files += candidate.normalize()
        finally stream.close()
      }
      Result.succeed(files.toList.distinct.sortBy(_.toString))
  end walk
end RegisteredSourceScope

final case class CensusRun(
    scopeRoot: Path,
    files: List[Path],
    results: List[(EngineId, EngineScanResult)]
)

object CensusRunner:

  def run(resolved: ResolvedPipeline)(using Frame): Result[LedgerScopeError, CensusRun] < Async =
    val metadata = RepoMetadata.load(resolved.repoRoot)
    RegisteredSourceScope.walk(metadata) match
      case kyo.Result.Failure(scopeError) => Result.fail(scopeError)
      case kyo.Result.Success(files) =>
        val fileArgs  = files.map(_.toString)
        val shapeArgs = ShapeArgs(FormatOption.Human, fileArgs, Set.empty, changed = false)
        for
          shape    <- EngineScanner.scanShape(shapeArgs, resolved.plan)
          javaLint <- EngineScanner.scanJavaLint(fileArgs, Present(resolved.repoRoot), resolved.plan)
          errorProne <- EngineScanner.scanErrorProne(
            fileArgs,
            Present(kyo.Path(resolved.repoRoot.toString)),
            resolved.plan
          )
        yield Result.succeed(
          CensusRun(
            resolved.repoRoot,
            files,
            List(
              (EngineId.AstGrep, shape),
              (EngineId.JavaLint, javaLint),
              (EngineId.ErrorProne, errorProne)
            )
          )
        )
    end match
  end run
end CensusRunner

enum LedgerPriorError derives CanEqual:
  case Missing(path: Path)
  case Malformed(path: Path, message: String)

  def render: String = this match
    case LedgerPriorError.Missing(path) =>
      s"fbr-gates: trusted prior ledger unavailable: $path does not exist; comparison cannot pass without an explicit prior revision"
    case LedgerPriorError.Malformed(path, message) =>
      s"fbr-gates: trusted prior ledger unavailable: $path is malformed ($message); comparison cannot pass"

enum LedgerVerb derives CanEqual:
  case Census, Apply, Verify

final case class LedgerArgs(
    verb: LedgerVerb,
    format: FormatOption,
    prior: Maybe[Path],
    enroll: List[EnrollTerm],
    enrollNew: Boolean = false
)

enum EnrollTermError derives CanEqual:
  case Invalid(term: String, detail: String)

  def message: String = this match
    case EnrollTermError.Invalid(term, detail) =>
      s"invalid --enroll term '$term' ($detail); expected <engine>:<rule>[:<subcheck>] with engine " +
        s"ast-grep|java-lint|error-prone and an exact rule id"

final case class EnrollTerm(engine: EngineId, ruleId: String, subcheck: Maybe[String]):
  def matches(identity: SemanticIdentity): Boolean =
    identity.engine == engine && identity.ruleId == ruleId && subcheck
      .map(expected =>
        identity.components.exists(component => component.name == "subcheck" && component.value == expected)
      )
      .getOrElse(true)

object EnrollTerm:

  def parseTerm(term: String): Result[EnrollTermError, EnrollTerm] =
    val segments = term.split(":", -1).toList
    segments match
      case engineText :: ruleId :: subcheckText :: Nil =>
        parseEngine(engineText, term) match
          case Result.Failure(error) => Result.fail(error)
          case Result.Success(engine) =>
            if ruleId.trim.isEmpty then Result.fail(EnrollTermError.Invalid(term, "empty rule id"))
            else if subcheckText.trim.isEmpty then Result.fail(EnrollTermError.Invalid(term, "empty subcheck segment"))
            else Result.succeed(EnrollTerm(engine, ruleId, Present(subcheckText)))
      case engineText :: ruleId :: Nil =>
        parseEngine(engineText, term) match
          case Result.Failure(error) => Result.fail(error)
          case Result.Success(engine) =>
            if ruleId.trim.isEmpty then Result.fail(EnrollTermError.Invalid(term, "empty rule id"))
            else Result.succeed(EnrollTerm(engine, ruleId, Absent))
      case _ =>
        Result.fail(EnrollTermError.Invalid(term, "expected one or two colons"))

  def parseAll(terms: List[String]): Result[EnrollTermError, List[EnrollTerm]] =
    terms.foldLeft[Result[EnrollTermError, List[EnrollTerm]]](Result.succeed(Nil)) { (accumulated, term) =>
      accumulated.flatMap(parsed => parseTerm(term).map(parsed :+ _))
    }

  private def parseEngine(engineText: String, term: String): Result[EnrollTermError, EngineId] =
    EngineId.fromRender(engineText) match
      case Present(engine) => Result.succeed(engine)
      case Absent          => Result.fail(EnrollTermError.Invalid(term, s"unknown engine '$engineText'"))
end EnrollTerm

final case class EngineCensusWire(engine: String, outcome: String, findings: Int, withIdentity: Int) derives kyo.Schema

final case class LedgerCensusWire(
    scopeRoot: String,
    fileCount: Int,
    complete: Boolean,
    reasons: List[String],
    baselinePresent: Boolean,
    engines: List[EngineCensusWire],
    added: List[String],
    removed: List[String],
    retained: Int,
    gated: List[String],
    proposalLedger: String
) derives kyo.Schema

final case class LedgerApplyWire(path: String, wrote: Boolean, noOp: Boolean, entries: Int) derives kyo.Schema

final case class LedgerVerifyWire(prior: String, verdict: String, additions: List[String], stale: List[String])
    derives kyo.Schema

object LedgerCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates ledger census [--enroll <engine>:<rule>[:<subcheck>]] [--format human|json]",
      "       fbr-gates ledger apply [--enroll <engine>:<rule>[:<subcheck>]] [--enroll-new] [--format human|json]",
      "       fbr-gates ledger verify --prior <ledger-file> [--enroll <engine>:<rule>[:<subcheck>]] [--format human|json]",
      "",
      "The ratchet ledger lifecycle. Ordinary scans (shape, java-lint, error-prone, all) are",
      "read-only against .fbr-gates.project-ledger; these commands are the only writers.",
      "",
      "census  Runs every engine over the registered project sources (the union of",
      "        source roots of modules registered in settings.gradle.kts: src/main/java,",
      "        src/dev/java, src/test/java), still excluding .git/.bleep/.bsp/.gradle/",
      "        target/build/dist/node_modules and the root buildSrc build-logic directory,",
      "        and prints the reviewable diff and the proposed canonical ledger",
      "        bytes, and writes nothing. Unparsable settings or zero registered modules",
      "        fail the census closed. Exit 0 only when the census is complete: every",
      "        engine completed with no error-kind diagnostics, no unenrollable",
      "        unstable identities, and no policy-coverage change since the baseline.",
      "        Compiler warning-kind diagnostics never block completeness; they stay",
      "        visible as diagnostics and findings. Enrollment-gated error-prone",
      "        heuristic identities never block completeness by presence (issue 063",
      "        ruling) and are reported in the gated list without being enrolled.",
      "apply   Writes exactly the previewed proposal atomically (same-directory temp file",
      "        plus atomic move), and only on a complete census. With no ledger file it",
      "        enrolls the census identities; afterwards it can only prune resolved",
      "        entries - additions are never enrolled unless --enroll-new is passed. With",
      "        --enroll-new, census identities matching --enroll terms are admitted as",
      "        additions (the census preview still shows the prune-only proposal).",
      "        Re-applying a matching proposal is a byte-identical no-op. Every failure",
      "        preserves the original bytes.",
      "verify  Acceptance comparison against an explicit trusted prior ledger file (for",
      "        example extracted from version control): hand-added entries fail even when a",
      "        matching finding exists, and entries missing from a complete census are",
      "        stale until pruned. A missing or malformed prior, or an incomplete census,",
      "        reports unavailable (exit 3) and never passes.",
      "",
      "--enroll <engine>:<rule>[:<subcheck>] is a repeatable enrollment allowlist term",
      "        (engine tokens ast-grep|java-lint|error-prone, exact rule ids, optional",
      "        subcheck matched against the identity's subcheck component). Without any",
      "        --enroll term every stable census identity is enrollable; with one or more",
      "        terms only matching identities enroll while non-matching ones are simply",
      "        outside enrollment scope - they are not gated or unenrollable reasons and",
      "        the error-prone gating law is unchanged. census, apply and verify share the",
      "        same effective set: pass identical terms to each. Baseline-prune semantics",
      "        are preserved (a filtered census can only prune, never add). Invalid terms",
      "        fail usage naming the term.",
      "",
      "Error Prone NO_IMPERATIVE_FOR_LOOPS identities come from a heuristic that cannot",
      "        establish Stable capability (issue 051 tracker gate); they stay gated and",
      "        never enroll while the findings stay enforceable by ordinary scans, and",
      "        gated presence alone never blocks completeness. Owned-exception identities",
      "        (placement and ErrorCode obligations) are Stable and enroll normally.",
      "",
      "Examples:",
      "  ./lint.sh ledger census",
      "  ./lint.sh ledger census --enroll java-lint:container-type-postfix-naming:optional --enroll ast-grep:shape-webservice-must-be-under-api-package",
      "  ./lint.sh ledger apply",
      "  git show HEAD:.fbr-gates.project-ledger > /tmp/prior-ledger",
      "  ./lint.sh ledger verify --prior /tmp/prior-ledger",
      ""
    ) ++ CliArgs.exitCodeLines

  def run(args: List[String])(using Frame): CliOutcome < Async =
    if args.exists(CliArgs.isHelpToken) then Sync.defer(CliArgs.helpOutcome(usageLines))
    else
      parseArgs(args) match
        case Result.Failure(outcome) => Sync.defer(outcome)
        case Result.Success(parsed) =>
          val start = java.nio.file.Paths.get("").toAbsolutePath.normalize()
          Sync.defer(ScanPipeline.resolve(start)).flatMap {
            case Result.Failure(error)    => Sync.defer(ScanPipeline.failureOutcome(error))
            case Result.Success(resolved) => execute(parsed, resolved)
          }

  private def parseArgs(args: List[String]): Result[CliOutcome, LedgerArgs] =
    Maybe.fromOption(args.headOption) match
      case Absent => Result.fail(CliArgs.usageOutcome("ledger requires a verb: census, apply or verify"))
      case Present(verbText) =>
        val verb: Maybe[LedgerVerb] = verbText match
          case "census" => Present(LedgerVerb.Census)
          case "apply"  => Present(LedgerVerb.Apply)
          case "verify" => Present(LedgerVerb.Verify)
          case _        => Absent
        verb match
          case Absent =>
            Result.fail(CliArgs.usageOutcome(s"unknown ledger verb $verbText (expected census|apply|verify)"))
          case Present(parsedVerb) =>
            parseOptions(parsedVerb, args.tail)

  private def parseOptions(verb: LedgerVerb, args: List[String]): Result[CliOutcome, LedgerArgs] =
    var format: FormatOption       = FormatOption.Human
    var prior: Maybe[Path]         = Absent
    var enrollTerms: List[String]  = Nil
    var enrollNew: Boolean         = false
    var rest                       = args
    var failure: Maybe[CliOutcome] = Absent
    while rest.nonEmpty && failure.isEmpty do
      val head = rest.head
      if head == "--format" then
        Maybe.fromOption(rest.drop(1).headOption) match
          case Present(value) =>
            CliArgs.parseFormatValue(value) match
              case Result.Success(parsed)  => format = parsed; rest = rest.drop(2)
              case Result.Failure(outcome) => failure = Present(outcome); rest = Nil
          case Absent => failure = Present(CliArgs.usageOutcome("--format requires a value")); rest = Nil
      else if head.startsWith("--format=") then
        CliArgs.parseFormatValue(head.substring("--format=".length)) match
          case Result.Success(parsed)  => format = parsed; rest = rest.tail
          case Result.Failure(outcome) => failure = Present(outcome); rest = Nil
      else if head == "--prior" then
        Maybe.fromOption(rest.drop(1).headOption) match
          case Present(value) => prior = Present(java.nio.file.Paths.get(value).toAbsolutePath); rest = rest.drop(2)
          case Absent         => failure = Present(CliArgs.usageOutcome("--prior requires a value")); rest = Nil
      else if head.startsWith("--prior=") then
        prior = Present(java.nio.file.Paths.get(head.substring("--prior=".length)).toAbsolutePath)
        rest = rest.tail
      else if head == "--enroll" then
        Maybe.fromOption(rest.drop(1).headOption) match
          case Present(value) => enrollTerms = enrollTerms :+ value; rest = rest.drop(2)
          case Absent         => failure = Present(CliArgs.usageOutcome("--enroll requires a value")); rest = Nil
      else if head == "--enroll-new" then
        enrollNew = true; rest = rest.tail
      else if head.startsWith("--enroll=") then
        enrollTerms = enrollTerms :+ head.substring("--enroll=".length)
        rest = rest.tail
      else
        failure = Present(CliArgs.usageOutcome(s"unknown ledger argument $head"))
        rest = Nil
      end if
    end while
    failure match
      case Present(outcome) => Result.fail(outcome)
      case Absent =>
        if verb == LedgerVerb.Verify && prior.isEmpty then
          Result.fail(CliArgs.usageOutcome("ledger verify requires --prior <ledger-file> (explicit trusted revision)"))
        else if verb != LedgerVerb.Verify && prior.isDefined then
          Result.fail(CliArgs.usageOutcome("--prior only applies to ledger verify"))
        else if verb != LedgerVerb.Apply && enrollNew then
          Result.fail(CliArgs.usageOutcome("--enroll-new only applies to ledger apply"))
        else
          EnrollTerm.parseAll(enrollTerms) match
            case Result.Failure(error) => Result.fail(CliArgs.usageOutcome(error.message))
            case Result.Success(parsedTerms) =>
              Result.succeed(LedgerArgs(verb, format, prior, parsedTerms, enrollNew))
  end parseOptions

  private def execute(parsed: LedgerArgs, resolved: ResolvedPipeline)(using Frame): CliOutcome < Async =
    val ledgerPath      = resolved.repoRoot.resolve(ScanPipeline.projectLedgerFileName)
    val baselinePresent = Files.isRegularFile(ledgerPath)
    for census <- CensusRunner.run(resolved) yield census match
      case kyo.Result.Failure(scopeError) =>
        CliOutcome(ExitCodes.EngineUnavailable, List(scopeError.render), Nil)
      case kyo.Result.Success(run) =>
        val assessment =
          CensusAssessment.assess(
            run.results,
            resolved.plan,
            baselinePresent,
            resolved.baseline,
            com.mylocal.linter.JavaLintKeyProviders.capabilities ++ ShapeIdentityAdapter.capabilities ++ com.mylocal.errorprone.ErrorProneSemanticKey.capability,
            parsed.enroll
          )
        val previewProposal = LedgerProposal.proposal(baselinePresent, resolved.baseline, assessment.censusIdentities)
        val applyProposal =
          if parsed.verb == LedgerVerb.Apply && parsed.enrollNew then
            LedgerProposal.proposal(
              baselinePresent,
              resolved.baseline,
              assessment.censusIdentities,
              enrollNew = true,
              enrollTerms = parsed.enroll
            )
          else previewProposal
        val diff = LedgerProposal.diff(resolved.baseline, assessment.censusIdentities, applyProposal)
        parsed.verb match
          case LedgerVerb.Census => censusOutcome(parsed, run, baselinePresent, assessment, diff, previewProposal)
          case LedgerVerb.Apply =>
            applyOutcome(parsed, run, ledgerPath, baselinePresent, assessment, diff, applyProposal)
          case LedgerVerb.Verify =>
            verifyOutcome(parsed, run, assessment, resolved)
  end execute

  private def engineWire(results: List[(EngineId, EngineScanResult)]): List[EngineCensusWire] =
    results.map { case (engine, result) =>
      EngineCensusWire(
        engine.render,
        outcomeName(result.outcomeClass),
        result.findings.size,
        result.findings.count(_.semanticIdentity.isDefined)
      )
    }

  private def outcomeName(outcomeClass: ScanOutcomeClass): String = outcomeClass match
    case ScanOutcomeClass.Completed         => "completed"
    case ScanOutcomeClass.Usage             => "usage"
    case ScanOutcomeClass.EngineUnavailable => "engine-unavailable"
    case ScanOutcomeClass.Help              => "help"

  private def rowOf(identity: SemanticIdentity): String =
    val text = RatchetLedgerCodec.encode(IdentitySet.withSorted(List(identity)))
    text.split("\n", -1).drop(2).headOption.getOrElse("")

  private def headLines(
      census: CensusRun,
      baselinePresent: Boolean,
      assessment: CensusAssessment
  ): List[String] =
    val verdict =
      if assessment.isComplete then "complete"
      else s"incomplete: ${assessment.reasons.mkString("; ")}"
    List(
      s"ledger census scope: ${census.scopeRoot} (registered-module source roots: ${RepoMetadata.load(census.scopeRoot).modules.size} modules, ${census.files.size} java files; excluded directories: ${(LedgerScope.excludedDirectoryNames ++ LedgerScope.rootOnlyExcludedDirectoryNames).toList.sorted.mkString(", ")}; root-only: ${LedgerScope.rootOnlyExcludedDirectoryNames.toList.sorted.mkString(", ")})"
    ) ++ engineWire(census.results).map(wire =>
      s"engine ${wire.engine}: ${wire.outcome} (${wire.findings} findings, ${wire.withIdentity} with identity)"
    ) ++ List(
      s"completeness: $verdict",
      if baselinePresent then "baseline: present" else "baseline: absent (first enrollment)"
    )

  private def censusOutcome(
      parsed: LedgerArgs,
      census: CensusRun,
      baselinePresent: Boolean,
      assessment: CensusAssessment,
      diff: LedgerDiff,
      proposal: IdentitySet
  ): CliOutcome =
    val exit = if assessment.isComplete then ExitCodes.Clean else ExitCodes.EngineUnavailable
    parsed.format match
      case FormatOption.Human =>
        val diffLines =
          diff.added.map(identity => s"+ ${rowOf(identity)}") ++
            diff.removed.map(identity => s"- ${rowOf(identity)}")
        CliOutcome(
          exit,
          headLines(census, baselinePresent, assessment) ++
            List(
              s"proposal: ${diff.added.size} added, ${diff.removed.size} removed (prune), ${diff.retained.size} retained"
            ) ++ assessment.gated.map(identity =>
              s"gated (enrollment-rejected): ${rowOf(identity)}"
            ) ++ diffLines ++ List("--- proposed ledger ---", RatchetLedgerCodec.encode(proposal).stripSuffix("\n")),
          Nil
        )
      case FormatOption.Json =>
        val wire = LedgerCensusWire(
          census.scopeRoot.toString,
          census.files.size,
          assessment.isComplete,
          assessment.reasons,
          baselinePresent,
          engineWire(census.results),
          diff.added.map(rowOf),
          diff.removed.map(rowOf),
          diff.retained.size,
          assessment.gated.map(rowOf),
          RatchetLedgerCodec.encode(proposal)
        )
        CliOutcome(exit, List(kyo.Json.encode(wire)), Nil)
    end match
  end censusOutcome

  private def applyOutcome(
      parsed: LedgerArgs,
      census: CensusRun,
      ledgerPath: Path,
      baselinePresent: Boolean,
      assessment: CensusAssessment,
      diff: LedgerDiff,
      proposal: IdentitySet
  ): CliOutcome =
    if !assessment.isComplete then
      CliOutcome(
        ExitCodes.EngineUnavailable,
        headLines(census, baselinePresent, assessment),
        assessment.reasons.map(reason => s"fbr-gates: ledger apply refused, original bytes preserved: $reason")
      )
    else
      val bytes   = RatchetLedgerCodec.encode(proposal).getBytes(StandardCharsets.UTF_8)
      val current = if baselinePresent then Maybe(Files.readAllBytes(ledgerPath)) else Absent
      val isNoOp  = current.exists(java.util.Arrays.equals(_, bytes))
      if isNoOp then applyRendered(parsed, ledgerPath, wrote = false, noOp = true, proposal.entries.size)
      else
        LedgerWriter.writeAtomically(ledgerPath, proposal, bytes) match
          case Result.Success(()) =>
            applyRendered(parsed, ledgerPath, wrote = true, noOp = false, proposal.entries.size)
          case Result.Failure(error) =>
            CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.render))

  private def applyRendered(
      parsed: LedgerArgs,
      ledgerPath: Path,
      wrote: Boolean,
      noOp: Boolean,
      entries: Int
  ): CliOutcome =
    parsed.format match
      case FormatOption.Human =>
        val verbLine =
          if noOp then s"ledger apply: no-op, $ledgerPath already matches the proposal ($entries entries)"
          else s"ledger apply: wrote $ledgerPath ($entries entries) atomically"
        CliOutcome(ExitCodes.Clean, List(verbLine), Nil)
      case FormatOption.Json =>
        CliOutcome(
          ExitCodes.Clean,
          List(kyo.Json.encode(LedgerApplyWire(ledgerPath.toString, wrote, noOp, entries))),
          Nil
        )

  private def loadPrior(path: Path): Result[LedgerPriorError, IdentitySet] =
    if !Files.isRegularFile(path) then Result.fail(LedgerPriorError.Missing(path))
    else
      RatchetLedgerCodec.decode(new String(Files.readAllBytes(path), StandardCharsets.UTF_8)) match
        case Result.Success(set)   => Result.succeed(set)
        case Result.Failure(error) => Result.fail(LedgerPriorError.Malformed(path, error.message))

  private def verifyOutcome(
      parsed: LedgerArgs,
      census: CensusRun,
      assessment: CensusAssessment,
      resolved: ResolvedPipeline
  ): CliOutcome =
    parsed.prior match
      case Absent => CliArgs.usageOutcome("ledger verify requires --prior <ledger-file>")
      case Present(priorPath) =>
        loadPrior(priorPath) match
          case Result.Failure(error) => CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.render))
          case Result.Success(prior) =>
            if !assessment.isComplete then
              CliOutcome(
                ExitCodes.EngineUnavailable,
                headLines(
                  census,
                  Files.isRegularFile(resolved.repoRoot.resolve(ScanPipeline.projectLedgerFileName)),
                  assessment
                ),
                assessment.reasons.map(reason => s"fbr-gates: ledger verify unavailable, census incomplete: $reason")
              )
            else
              LedgerProposal.verify(resolved.baseline, prior, assessment.censusIdentities) match
                case VerifyVerdict.Passed =>
                  parsed.format match
                    case FormatOption.Human =>
                      CliOutcome(
                        ExitCodes.Clean,
                        List(
                          s"ledger verify: PASS (${resolved.baseline.entries.size} current entries, no additions vs trusted prior, no stale entries)"
                        ),
                        Nil
                      )
                    case FormatOption.Json =>
                      CliOutcome(
                        ExitCodes.Clean,
                        List(kyo.Json.encode(LedgerVerifyWire(priorPath.toString, "pass", Nil, Nil))),
                        Nil
                      )
                case VerifyVerdict.Violations(additions, stale) =>
                  parsed.format match
                    case FormatOption.Human =>
                      CliOutcome(
                        ExitCodes.FindingsAtError,
                        List("ledger verify: FAIL") ++
                          additions.map(identity => s"addition vs trusted prior: ${rowOf(identity)}") ++
                          stale.map(identity => s"stale entry (resolved, prune via ledger apply): ${rowOf(identity)}"),
                        Nil
                      )
                    case FormatOption.Json =>
                      CliOutcome(
                        ExitCodes.FindingsAtError,
                        List(
                          kyo.Json.encode(
                            LedgerVerifyWire(priorPath.toString, "fail", additions.map(rowOf), stale.map(rowOf))
                          )
                        ),
                        Nil
                      )
  end verifyOutcome
end LedgerCommand
