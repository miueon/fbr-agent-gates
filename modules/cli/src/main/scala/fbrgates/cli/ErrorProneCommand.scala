package fbrgates.cli

import com.mylocal.errorprone.{ErrorProneChildPlan, ErrorProneChildPolicy, ErrorProneChildRule}
import fbrgates.rules.{EngineId, Severity}
import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import scala.collection.mutable.ListBuffer

object ErrorProneCommand:

  val protocolPrefix: String        = "FBRGATES_EP/1 "
  private val findingPrefix: String = "FBRGATES_EP_FINDING "
  private val errorPrefix: String   = "FBRGATES_EP_ERROR "

  def run(args: List[String])(using Frame): CliOutcome < Async =
    CliParsing.parseFormat(args) match
      case Result.Failure(formatOutcome) => Sync.defer(formatOutcome)
      case Result.Success((format, remaining)) =>
        if ChangedFileSelector.containsChangedOption(remaining) && !CliParsing.containsHelpToken(remaining) then
          runChanged(remaining, format)
        else runWithFormat(remaining, format)

  private def runChanged(args: List[String], format: FormatOption)(using Frame): CliOutcome < Async =
    val stripped = ChangedFileSelector.withoutChangedOption(args)
    if ChangedFileSelector.explicitFileArguments(stripped).nonEmpty then Sync.defer(ChangedFileSelector.conflictOutcome)
    else
      for
        invocationDir <- Sync.defer(Paths.get("").toAbsolutePath.normalize())
        selection     <- ChangedFileSelector.select(invocationDir)
        outcome <- selection match
          case Result.Failure(outcome) => Sync.defer(outcome)
          case Result.Success(selected) =>
            if selected.files.isEmpty then Sync.defer(ChangedFileSelector.emptyOutcome)
            else
              scan(stripped ++ selected.files, Present(kyo.Path(selected.repoRoot.toString)))
                .map(result => renderScan(result, format))
      yield outcome

  private def runWithFormat(args: List[String], format: FormatOption)(using Frame): CliOutcome < Async =
    scan(args).map(result => renderScan(result, format))

  def outcomeFromWorker(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String]
  )(using Frame): CliOutcome < Sync =
    outcomeFromWorker(childExitCode, stdoutLines, stderrLines, FormatOption.Human)

  def outcomeFromWorker(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String],
      format: FormatOption
  )(using Frame): CliOutcome < Sync =
    scanWorkerResult(childExitCode, stdoutLines, stderrLines).map(result => renderScan(result, format))

  private def childPlanFromProjectPlan(plan: ProjectPlan): Result[ProjectPolicyError, ErrorProneChildPlan] =
    val unsupported = plan.rules.toSeq.collect {
      case ((engine, ruleId), resolved) if engine == EngineId.ErrorProne && resolved.options.nonEmpty =>
        (engine, ruleId, resolved.options.keys.toSeq.sorted.mkString(","))
    }
    if unsupported.nonEmpty then
      val (engine, ruleId, keys) = unsupported.head
      val file                   = plan.configFile.getOrElse(java.nio.file.Paths.get(ProjectPolicy.configFileName))
      Result.fail(
        ProjectPolicyError(
          file,
          s"rules.${engine.render}.$ruleId.options",
          s"unsupported error-prone detector options rejected before execution: $keys"
        )
      )
    else
      val rules = plan.rules.toSeq.collect { case ((EngineId.ErrorProne, ruleId), resolved) =>
        ruleId -> ErrorProneChildRule(ruleId, resolved.isEnabled, resolved.severity, resolved.include, resolved.exclude)
      }
      Result.succeed(ErrorProneChildPolicy.fromResolvedRules(rules))
  end childPlanFromProjectPlan

  private def encodeChildPlan(plan: ErrorProneChildPlan): String =
    java.util.Base64.getEncoder.encodeToString(ErrorProneChildPolicy.encode(plan).getBytes(StandardCharsets.UTF_8))

  def scan(args: List[String], workDir: Maybe[kyo.Path] = Absent)(using
      Frame
  ): EngineScanResult < (Async & Sync) =
    for
      jdk           <- ErrorProneChildLauncher.jdkDescription
      invocationDir <- Sync.defer(Paths.get("").toAbsolutePath.normalize())
      policyOutcome <- Sync.defer(ProjectPolicy.resolve(invocationDir))
      result <- policyOutcome match
        case Result.Failure(error) =>
          Sync.defer(
            EngineScanResult(Nil, List(error.render), ScanOutcomeClass.Usage, ExitCodes.Usage)
          )
        case Result.Success(plan) =>
          childPlanFromProjectPlan(plan) match
            case Result.Failure(error) =>
              Sync.defer(
                EngineScanResult(Nil, List(error.render), ScanOutcomeClass.Usage, ExitCodes.Usage)
              )
            case Result.Success(childPlan) =>
              val payload = Present(encodeChildPlan(childPlan))
              ErrorProneChildLauncher.selfJar.fold(
                Sync.defer(
                  EngineScanResult(
                    Nil,
                    List(
                      s"fbr-gates: error-prone requires the packaged fbr-gates jar to re-exec itself as a child JVM on $jdk; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}"
                    ),
                    ScanOutcomeClass.EngineUnavailable,
                    ExitCodes.EngineUnavailable
                  )
                )
              )(jar => launchAndScan(args, jar, jdk, workDir, payload))
    yield result

  private def launchAndScan(
      args: List[String],
      jar: kyo.Path,
      jdk: String,
      workDir: Maybe[kyo.Path],
      childPlanPayload: Maybe[String]
  )(using
      Frame
  ): EngineScanResult < (Async & Sync) =
    ErrorProneChildLauncher.launch(args, jar, workDir, childPlanPayload).flatMap {
      case Result.Failure(spawnError) =>
        Sync.defer(
          EngineScanResult(
            Nil,
            List(
              s"fbr-gates: could not start the error-prone child JVM on $jdk; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}; spawn error: $spawnError"
            ),
            ScanOutcomeClass.EngineUnavailable,
            ExitCodes.EngineUnavailable
          )
        )
      case Result.Success(child) => scanWorkerResult(child.exitCode, child.stdoutLines, child.stderrLines)
    }

  def scanWorkerResult(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String]
  )(using Frame): EngineScanResult < Sync =
    ErrorProneChildLauncher.jdkDescription.map { jdk =>
      stdoutLines match
        case header :: payload if header.startsWith(protocolPrefix) =>
          val kind = header.stripPrefix(protocolPrefix).split(" ").headOption.getOrElse("")
          kind match
            case "help"  => EngineScanResult(Nil, payload, ScanOutcomeClass.Help, ExitCodes.Clean)
            case "usage" => EngineScanResult(Nil, payload ++ stderrLines, ScanOutcomeClass.Usage, ExitCodes.Usage)
            case "incomplete" =>
              EngineScanResult(
                Nil,
                payload ++ stderrLines,
                ScanOutcomeClass.EngineUnavailable,
                ExitCodes.EngineUnavailable
              )
            case "completed" => scanCompleted(payload, stderrLines)
            case "policy-rejected" =>
              EngineScanResult(Nil, payload ++ stderrLines, ScanOutcomeClass.Usage, ExitCodes.Usage)
            case _ => flagRejectionResult(childExitCode, stderrLines, jdk)
        case _ => flagRejectionResult(childExitCode, stderrLines, jdk)
    }

  private def renderScan(result: EngineScanResult, format: FormatOption): CliOutcome =
    result match
      case EngineScanResult(_, lines, ScanOutcomeClass.Help, _) =>
        CliOutcome(ExitCodes.Clean, lines, Nil)
      case EngineScanResult(_, diagnostics, ScanOutcomeClass.Usage, _) =>
        CliOutcome(ExitCodes.Usage, Nil, diagnostics)
      case EngineScanResult(_, diagnostics, ScanOutcomeClass.EngineUnavailable, _) =>
        CliOutcome(ExitCodes.EngineUnavailable, Nil, diagnostics)
      case EngineScanResult(findings, diagnostics, ScanOutcomeClass.Completed, exitFloor) =>
        CliOutcome(
          FindingAggregation.exitCode(exitFloor, findings, isEngineFailed = false),
          findings.map(finding =>
            if format == FormatOption.Json then ReportRender.json(finding)
            else ReportRender.human(finding)
          ),
          diagnostics
        )

  def toFinding(file: String, line: Int, rule: String, message: String, severity: String): Finding =
    Finding(
      file = file,
      line = line,
      span = Absent,
      rule = rule,
      severity = Severity.fromRender(severity).getOrElse(Severity.Info),
      engine = EngineId.ErrorProne,
      message = message,
      witness = s"error-prone@$rule"
    )

  private def scanCompleted(
      payload: List[String],
      stderrLines: List[String]
  ): EngineScanResult =
    val findings  = ListBuffer.empty[Finding]
    val errors    = ListBuffer.empty[String]
    var malformed = false
    payload.foreach { line =>
      if line.startsWith(findingPrefix) then
        decodeFinding(line.stripPrefix(findingPrefix)) match
          case Present(finding) => findings += finding
          case Absent           => malformed = true
      else if line.startsWith(errorPrefix) then
        decodeText(line.stripPrefix(errorPrefix)) match
          case Present(text) => errors += text
          case Absent        => malformed = true
      else malformed = true
    }
    if malformed then
      EngineScanResult(
        Nil,
        List("fbr-gates: error-prone child produced a malformed protocol line; engine unavailable") ++ stderrLines,
        ScanOutcomeClass.EngineUnavailable,
        ExitCodes.EngineUnavailable
      )
    else
      EngineScanResult(
        findings.toList,
        errors.map(error => s"error: $error").toList ++ stderrLines,
        ScanOutcomeClass.Completed,
        if errors.nonEmpty then ExitCodes.FindingsAtError else ExitCodes.Clean
      )
  end scanCompleted

  private def decodeFinding(payload: String): Maybe[Finding] =
    payload.split(" ", -1).toList match
      case List(encodedFile, lineText, encodedRule, severity, encodedMessage, encodedIdentity) =>
        for
          file     <- decodeText(encodedFile)
          line     <- Maybe.fromOption(lineText.toIntOption)
          rule     <- decodeText(encodedRule)
          message  <- decodeText(encodedMessage)
          identity <- decodeText(encodedIdentity)
        yield toFinding(file, line, rule, message, severity).copy(semanticIdentity = decodeIdentity(identity))
      case List(encodedFile, lineText, encodedRule, severity, encodedMessage) =>
        for
          file    <- decodeText(encodedFile)
          line    <- Maybe.fromOption(lineText.toIntOption)
          rule    <- decodeText(encodedRule)
          message <- decodeText(encodedMessage)
        yield toFinding(file, line, rule, message, severity)
      case _ => Absent

  private def decodeIdentity(text: String): Maybe[fbrgates.rules.SemanticIdentity] =
    if text.trim.isEmpty then Absent
    else
      fbrgates.rules.RatchetLedgerCodec.decode(text) match
        case kyo.Result.Success(set) => Maybe.fromOption(set.entries.headOption)
        case _                       => Absent

  private def decodeText(encoded: String): Maybe[String] =
    Base64.decode(encoded).toMaybe.map(bytes => new String(bytes.toArray, StandardCharsets.UTF_8))

  private def flagRejectionResult(childExitCode: Int, stderrLines: List[String], jdk: String): EngineScanResult =
    val childStderr = stderrLines.filter(_.trim.nonEmpty).take(5)
    EngineScanResult(
      Nil,
      List(
        s"fbr-gates: error-prone child JVM did not produce a worker result (child exit $childExitCode) on $jdk; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}"
      ) ++ childStderr.map(line => s"fbr-gates: child stderr: $line"),
      ScanOutcomeClass.EngineUnavailable,
      ExitCodes.EngineUnavailable
    )
end ErrorProneCommand
