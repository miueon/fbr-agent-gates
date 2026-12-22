package com.mylocal.tooling

import java.nio.file.Path
import scala.collection.mutable.ListBuffer

case class LintFinding(
  file: String,
  line: Int,
  rule: String,
  message: String,
  severity: String = "error"
):
  def render: String =
    val location = if line > 0 then s"$file:$line" else file
    val advisoryMarker = if severity == "warning" then "[advisory] " else ""
    s"$location: ${rule}: $advisoryMarker$message"

case class ScanReport(
  findings: Seq[LintFinding],
  errors: Seq[String] = Nil
):
  def hasFailures: Boolean = findings.exists(_.severity != "warning") || errors.nonEmpty

case class ScanCliOptions(
  filePaths: Seq[String],
  moduleOverride: Option[String],
  ruleFilter: Set[String]
):
  def normalizedRuleFilter: Set[String] =
    ruleFilter.map(_.trim).filter(_.nonEmpty).map(_.toLowerCase)

object ScanCliOptions:
  def parse(args: Array[String]): ScanCliOptions =
    val files = ListBuffer.empty[String]
    var moduleOverride: Option[String] = None
    var ruleFilter = Set.empty[String]

    var index = 0
    while index < args.length do
      args(index) match
        case "--module" =>
          moduleOverride = Some(requireValue(args, index, "--module"))
          index += 2
        case "--rules" =>
          ruleFilter = requireValue(args, index, "--rules").split(",").toSet
          index += 2
        case "--help" | "-h" =>
          throw new IllegalArgumentException(helpRequestedMessage)
        case value if value.startsWith("--module=") =>
          moduleOverride = Some(value.stripPrefix("--module="))
          index += 1
        case value if value.startsWith("--rules=") =>
          ruleFilter = value.stripPrefix("--rules=").split(",").toSet
          index += 1
        case file =>
          files += file
          index += 1

    if files.isEmpty then
      throw new IllegalArgumentException(missingFilesMessage)

    ScanCliOptions(files.toList, moduleOverride.map(normalizeModulePath), ruleFilter)

  private def requireValue(args: Array[String], index: Int, flag: String): String =
    Option.when(index + 1 < args.length)(args(index + 1)).getOrElse {
      throw new IllegalArgumentException(s"Missing value for $flag")
    }

  private def normalizeModulePath(modulePath: String): String =
    Option.when(modulePath.startsWith(":"))(modulePath).getOrElse(s":$modulePath")

  private val missingFilesMessage =
    "At least one Java file path is required. Use --help for usage."

  val helpRequestedMessage =
    "Usage: <tool> [--module <gradle-module>] [--rules <comma-separated-rule-ids>] <File.java> [<File2.java> ...]"

case class ModuleScanRequest(
  module: RepoModule,
  files: Seq[Path]
)

object RuleFilter:
  def accepts(ruleId: String, aliases: Set[String], normalizedRuleFilter: Set[String]): Boolean =
    normalizedRuleFilter.isEmpty ||
    (aliases + ruleId).map(_.toLowerCase).exists(normalizedRuleFilter.contains)
