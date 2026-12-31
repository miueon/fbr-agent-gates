package com.mylocal.tooling

import caseapp.core.parser.Parser
import fbrgates.rules.{SemanticIdentity, Severity}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.Path

case class LintFinding(
    file: String,
    line: Int,
    rule: String,
    message: String,
    severity: Severity = Severity.Error,
    module: String = "",
    semanticIdentity: Maybe[fbrgates.rules.SemanticIdentity] = Absent,
    isSuppressed: Boolean = false,
    identity: Maybe[SemanticIdentity] = Absent
):
  def render: String =
    val location       = if line > 0 then s"$file:$line" else file
    val advisoryMarker = if severity == Severity.Warning then "[advisory] " else ""
    s"$location: ${rule}: $advisoryMarker$message"

case class ScanReport(
    findings: Seq[LintFinding],
    errors: Seq[String] = Nil
):
  def hasFailures: Boolean = findings.exists(_.severity != Severity.Warning) || errors.nonEmpty

case class ScanCliOptions(
    filePaths: Seq[String],
    moduleOverride: Maybe[String],
    ruleFilter: Set[String]
):
  def normalizedRuleFilter: Set[String] =
    ruleFilter.map(_.trim).filter(_.nonEmpty).map(_.toLowerCase)

object ScanCliOptions:
  private final case class RawScanOptions(
      module: String = "",
      rules: List[String] = Nil
  )

  def parse(args: Array[String]): Result[String, ScanCliOptions] =
    if args.exists(token => token == "--help" || token == "-h") then Result.fail(helpRequestedMessage)
    else
      Parser[RawScanOptions].ignoreUnrecognized
        .parse(args.toList)
        .fold(
          error => Result.fail(error.message),
          pair =>
            if pair._2.isEmpty then Result.fail(missingFilesMessage)
            else
              Result.succeed(
                ScanCliOptions(
                  pair._2,
                  if pair._1.module.isEmpty then Absent else Present(RepoMetadata.normalizeModulePath(pair._1.module)),
                  pair._1.rules.flatMap(_.split(",")).toSet
                )
              )
        )
  end parse

  private val missingFilesMessage =
    "At least one Java file path is required. Use --help for usage."

  // Internal sentinel: engines compare against it to classify --help; each engine renders its own usage text.
  val helpRequestedMessage = "fbr-gates: help requested"
end ScanCliOptions

case class ModuleScanRequest(
    module: RepoModule,
    files: Seq[Path]
)

object RuleFilter:
  def accepts(ruleId: String, aliases: Set[String], normalizedRuleFilter: Set[String]): Boolean =
    normalizedRuleFilter.isEmpty ||
      (aliases + ruleId).map(_.toLowerCase).exists(normalizedRuleFilter.contains)
