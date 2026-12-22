package fbrgates.cli

import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.collection.mutable.ListBuffer
import scala.util.Try

object ErrorProneCommand:

  val protocolPrefix: String = "FBRGATES_EP/1 "
  private val findingPrefix: String = "FBRGATES_EP_FINDING "
  private val errorPrefix: String = "FBRGATES_EP_ERROR "

  def run(args: List[String]): CliOutcome =
    FormatExtraction.extract(args) match
      case Left(formatOutcome) => formatOutcome
      case Right((format, remaining)) => runWithFormat(remaining, format)

  private def runWithFormat(args: List[String], format: FormatOption): CliOutcome =
    renderScan(scan(args), format)

  def outcomeFromWorker(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String],
  ): CliOutcome =
    outcomeFromWorker(childExitCode, stdoutLines, stderrLines, FormatOption.Human)

  def outcomeFromWorker(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String],
      format: FormatOption,
  ): CliOutcome =
    renderScan(scanWorkerResult(childExitCode, stdoutLines, stderrLines), format)

  def scan(args: List[String]): EngineScanResult =
    ErrorProneChildLauncher.selfJar match
      case None =>
        EngineScanResult(
          Nil,
          List(
            s"fbr-gates: error-prone requires the packaged fbr-gates jar to re-exec itself as a child JVM on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}",
          ),
          ScanOutcomeClass.EngineUnavailable,
          ExitCodes.EngineUnavailable,
        )
      case Some(jar) =>
        ErrorProneChildLauncher.launch(args, jar) match
          case Left(spawnError) =>
            EngineScanResult(
              Nil,
              List(
                s"fbr-gates: could not start the error-prone child JVM on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}; spawn error: $spawnError",
              ),
              ScanOutcomeClass.EngineUnavailable,
              ExitCodes.EngineUnavailable,
            )
          case Right(child) => scanWorkerResult(child.exitCode, child.stdoutLines, child.stderrLines)

  def scanWorkerResult(
      childExitCode: Int,
      stdoutLines: List[String],
      stderrLines: List[String],
  ): EngineScanResult =
    stdoutLines match
      case header :: payload if header.startsWith(protocolPrefix) =>
        val kind = header.stripPrefix(protocolPrefix).split(" ").headOption.getOrElse("")
        kind match
          case "help"       => EngineScanResult(Nil, payload, ScanOutcomeClass.Help, ExitCodes.Clean)
          case "usage"      => EngineScanResult(Nil, payload ++ stderrLines, ScanOutcomeClass.Usage, ExitCodes.Usage)
          case "incomplete" => EngineScanResult(Nil, payload ++ stderrLines, ScanOutcomeClass.EngineUnavailable, ExitCodes.EngineUnavailable)
          case "completed"  => scanCompleted(payload, stderrLines)
          case _            => flagRejectionResult(childExitCode, stderrLines)
      case _ => flagRejectionResult(childExitCode, stderrLines)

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
          diagnostics,
        )


  def toFinding(file: String, line: Int, rule: String, message: String, severity: String): Finding =
    Finding(
      file = file,
      line = line,
      span = None,
      rule = rule,
      severity = severity match
        case "warning" => Severity.Warning
        case "error"   => Severity.Error
        case other     => Severity.fromRender(other),
      engine = EngineId.ErrorProne,
      message = message,
      witness = s"error-prone@$rule",
    )

  private def scanCompleted(
      payload: List[String],
      stderrLines: List[String],
  ): EngineScanResult =
    val findings = ListBuffer.empty[Finding]
    val errors = ListBuffer.empty[String]
    var malformed = false
    payload.foreach { line =>
      if line.startsWith(findingPrefix) then
        decodeFinding(line.stripPrefix(findingPrefix)) match
          case Some(finding) => findings += finding
          case None          => malformed = true
      else if line.startsWith(errorPrefix) then
        decodeText(line.stripPrefix(errorPrefix)) match
          case Some(text) => errors += text
          case None       => malformed = true
      else malformed = true
    }
    if malformed then
      EngineScanResult(
        Nil,
        List("fbr-gates: error-prone child produced a malformed protocol line; engine unavailable") ++ stderrLines,
        ScanOutcomeClass.EngineUnavailable,
        ExitCodes.EngineUnavailable,
      )
    else
      EngineScanResult(
        findings.toList,
        errors.map(error => s"error: $error").toList ++ stderrLines,
        ScanOutcomeClass.Completed,
        if errors.nonEmpty then ExitCodes.FindingsAtError else ExitCodes.Clean,
      )

  private def decodeFinding(payload: String): Option[Finding] =
    payload.split(" ", -1).toList match
      case List(encodedFile, lineText, encodedRule, severity, encodedMessage) =>
        for
          file    <- decodeText(encodedFile)
          line    <- lineText.toIntOption
          rule    <- decodeText(encodedRule)
          message <- decodeText(encodedMessage)
        yield toFinding(file, line, rule, message, severity)
      case _ => None

  private def decodeText(encoded: String): Option[String] =
    Try(new String(Base64.getDecoder.decode(encoded), StandardCharsets.UTF_8)).toOption

  private def flagRejectionResult(childExitCode: Int, stderrLines: List[String]): EngineScanResult =
    val childStderr = stderrLines.filter(_.trim.nonEmpty).take(5)
    EngineScanResult(
      Nil,
      List(
        s"fbr-gates: error-prone child JVM did not produce a worker result (child exit $childExitCode) on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}",
      ) ++ childStderr.map(line => s"fbr-gates: child stderr: $line"),
      ScanOutcomeClass.EngineUnavailable,
      ExitCodes.EngineUnavailable,
    )