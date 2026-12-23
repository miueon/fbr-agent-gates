package fbrgates.cli
import com.mylocal.errorprone.{ErrorProneResult, ErrorProneScan}
import fbrgates.rules.Severity
import kyo.{Base64, Maybe, Span}

import java.nio.charset.StandardCharsets

object ErrorProneWorker:

  def run(args: List[String]): CliOutcome =
    if markerPresent then execute(args) else refused

  private def markerPresent: Boolean =
    Maybe(System.getenv(ErrorProneChildLauncher.markerEnvironmentVariable))
      .contains(ErrorProneChildLauncher.markerValue)

  private def refused: CliOutcome =
    CliOutcome(
      ExitCodes.EngineUnavailable,
      Nil,
      List(
        s"fbr-gates: ${ErrorProneChildLauncher.workerCommand} is an internal worker path for the packaged jar re-exec; it requires the ${ErrorProneChildLauncher.markerEnvironmentVariable} launcher marker and refuses to run checks directly"
      )
    )

  private def execute(args: List[String]): CliOutcome =
    ErrorProneScan.invoke(args.toArray) match
      case ErrorProneResult.Help(lines) =>
        CliOutcome(ExitCodes.Clean, header("help") :: lines, Nil)
      case ErrorProneResult.Usage(lines) =>
        CliOutcome(ExitCodes.Usage, header("usage") :: lines, Nil)
      case ErrorProneResult.Completed(report) =>
        val findingLines = report.findings.map { finding =>
          s"FBRGATES_EP_FINDING ${encode(finding.file)} ${finding.line} ${encode(finding.rule)} ${finding.severity.render} ${encode(finding.message)}"
        }
        val errorLines = report.errors.map(error => s"FBRGATES_EP_ERROR ${encode(error)}")
        val exitCode =
          if report.errors.nonEmpty || report.findings.exists(_.severity == Severity.Error) then
            ExitCodes.FindingsAtError
          else ExitCodes.Clean
        CliOutcome(exitCode, header("completed") :: (findingLines ++ errorLines).toList, Nil)
      case ErrorProneResult.Incomplete(diagnostics) =>
        CliOutcome(ExitCodes.EngineUnavailable, header("incomplete") :: diagnostics, Nil)

  private def header(kind: String): String =
    s"${ErrorProneCommand.protocolPrefix}$kind pid=${ProcessHandle.current().pid()}"

  private def encode(value: String): String =
    Base64.encode(Span.from(value.getBytes(StandardCharsets.UTF_8)))
end ErrorProneWorker
