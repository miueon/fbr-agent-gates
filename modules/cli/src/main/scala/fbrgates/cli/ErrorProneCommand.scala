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
    ErrorProneChildLauncher.selfJar match
      case None =>
        CliOutcome(
          ExitCodes.EngineUnavailable,
          Nil,
          List(
            s"fbr-gates: error-prone requires the packaged fbr-gates jar to re-exec itself as a child JVM on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}",
          ),
        )
      case Some(jar) =>
        ErrorProneChildLauncher.launch(args, jar) match
          case Left(spawnError) =>
            CliOutcome(
              ExitCodes.EngineUnavailable,
              Nil,
              List(
                s"fbr-gates: could not start the error-prone child JVM on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}; spawn error: $spawnError",
              ),
            )
          case Right(child) => outcomeFromWorker(child.exitCode, child.stdoutLines, child.stderrLines)

  def outcomeFromWorker(childExitCode: Int, stdoutLines: List[String], stderrLines: List[String]): CliOutcome =
    stdoutLines match
      case header :: payload if header.startsWith(protocolPrefix) =>
        val kind = header.stripPrefix(protocolPrefix).split(" ").headOption.getOrElse("")
        kind match
          case "help"       => CliOutcome(ExitCodes.Clean, payload, stderrLines)
          case "usage"      => CliOutcome(ExitCodes.Usage, Nil, payload ++ stderrLines)
          case "incomplete" => CliOutcome(ExitCodes.EngineUnavailable, Nil, payload ++ stderrLines)
          case "completed"  => completedOutcome(payload, stderrLines)
          case _            => flagRejectionOutcome(childExitCode, stderrLines)
      case _ => flagRejectionOutcome(childExitCode, stderrLines)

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
      engine = "error-prone",
      message = message,
      witness = s"error-prone@$rule",
    )

  private def completedOutcome(payload: List[String], stderrLines: List[String]): CliOutcome =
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
      CliOutcome(
        ExitCodes.EngineUnavailable,
        Nil,
        List("fbr-gates: error-prone child produced a malformed protocol line; engine unavailable") ++ stderrLines,
      )
    else
      CliOutcome(
        exitCode =
          if errors.nonEmpty || findings.exists(_.severity == Severity.Error) then ExitCodes.FindingsAtError
          else ExitCodes.Clean,
        stdout = findings.map(finding => ReportRender.human(finding)).toList,
        stderr = errors.map(error => s"error: $error").toList ++ stderrLines,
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

  private def flagRejectionOutcome(childExitCode: Int, stderrLines: List[String]): CliOutcome =
    val childStderr = stderrLines.filter(_.trim.nonEmpty).take(5)
    CliOutcome(
      ExitCodes.EngineUnavailable,
      Nil,
      List(
        s"fbr-gates: error-prone child JVM did not produce a worker result (child exit $childExitCode) on ${ErrorProneChildLauncher.jdkDescription}; required flags: ${ErrorProneChildLauncher.requiredFlagsDescription}",
      ) ++ childStderr.map(line => s"fbr-gates: child stderr: $line"),
    )