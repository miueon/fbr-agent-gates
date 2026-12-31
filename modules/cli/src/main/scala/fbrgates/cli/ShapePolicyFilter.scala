package fbrgates.cli

import fbrgates.rules.EngineId
import kyo.{Absent, Maybe, Present}

// Raw native result normalization (issue 048 A4): decoder output keeps the
// detector id and the normalized repo-relative source path before any policy
// filtering. A finding whose file is absolute (outside the repo or emitted
// absolute by the engine) is relativized by the caller against the repo root
// when possible; this object owns the lexical normalization only.
object FindingNormalization:

  def normalizePath(file: String): String =
    val unified = file.replace('\\', '/')
    val stripped =
      if unified.startsWith("./") then unified.substring(2) else unified
    normalizeSegments(stripped)

  private def normalizeSegments(path: String): String =
    val segments = scala.collection.mutable.ArrayBuffer.empty[String]
    path.split("/").foreach { segment =>
      segment match
        case "" | "." => ()
        case ".." =>
          if segments.nonEmpty && segments.last != ".." then segments.remove(segments.length - 1)
          else segments += segment
        case other => segments += other
    }
    segments.mkString("/")

// Stable semantic identity for a finding (issue 048 A3): engine + detector id
// + normalized repo-relative path + start column. Line, absolute-path and
// message text are deliberately excluded so the key survives line movement
// and message rewording while remaining specific to the construct site.
final case class FindingKey(engine: EngineId, rule: String, file: String, startColumn: Int):
  def render: String = s"${engine.render}:${rule}:${file}@${startColumn}"

object FindingKeyProvider:
  def keyOf(finding: Finding): FindingKey =
    FindingKey(
      finding.engine,
      finding.rule,
      FindingNormalization.normalizePath(finding.file),
      finding.span.map(_.startColumn).getOrElse(0)
    )

// Applies a resolved ProjectPlan to completed raw findings (issue 048):
// config-disabled rules never emit (CLI selection is intersected, never
// re-enables), a non-empty include list restricts, exclusions win over
// includes, and severity is overridden from the plan. Disabled check uses
// ProjectPolicy.intersectSelection so the plan stays the single owner.
object ShapePlanFilter:

  def applyPlan(
      plan: ProjectPlan,
      cliSelected: Set[String],
      findings: List[Finding]
  ): List[Finding] =
    val allowedRules =
      ProjectPolicy.intersectPlanSelection(plan, EngineId.AstGrep, cliSelected, findings.map(_.rule).toSet)
    findings.flatMap { finding =>
      if !allowedRules.contains(finding.rule) then Maybe.Absent
      else
        Maybe.fromOption(plan.rules.get((EngineId.AstGrep, finding.rule))) match
          case Maybe.Absent => Present(finding)
          case Present(resolved) =>
            val normalized = FindingNormalization.normalizePath(finding.file)
            val included =
              resolved.include.isEmpty || resolved.include.exists(glob => globMatches(glob, normalized))
            val excluded = resolved.exclude.exists(glob => globMatches(glob, normalized))
            if !included || excluded then Maybe.Absent
            else if finding.rule == messageContractRule && !inMessageScope(normalized, resolved) then Maybe.Absent
            else if finding.rule == misspelledSegmentRule then misspelledOutcome(finding, resolved)
            else Present(finding.copy(severity = resolved.severity))
    }
  end applyPlan

  private val messageContractRule      = "shape-kafka-impl-forbid-message-contract-definitions"
  private val misspelledSegmentRule    = "shape-forbid-misspelled-package-segment"
  private val defaultForbiddenSegments = Map("kakfa" -> "kafka")
  private val candidateMessagePrefix   = "forbidden-package-segment:"

  private def inMessageScope(path: String, resolved: ResolvedRule): Boolean =
    val segments = path.split("/").toList
    val required = Maybe
      .fromOption(resolved.options.get("implscope"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words)
        case _                                 => Absent
      }
      .getOrElse(Set.empty[String])
    val inScope  = required.forall(segments.contains)
    val external = segments.sliding(2).exists { case Seq(a, b) => a == "kafka" && b == "external"; case _ => false }
    val inInterface =
      segments.exists(segment => segment == "service-interface" || segment.endsWith("-service-interface"))
    inScope && !external && !inInterface
  end inMessageScope

  private def misspelledOutcome(finding: Finding, resolved: ResolvedRule): Maybe[Finding] =
    val effective = Maybe
      .fromOption(resolved.options.get("forbiddensegments"))
      .flatMap {
        case TypedOptionValue.SegmentMap(entries) => Present(entries)
        case _                                    => Absent
      }
      .getOrElse(defaultForbiddenSegments)
    val packageSegments =
      if finding.message.startsWith(candidateMessagePrefix) then
        finding.message.stripPrefix(candidateMessagePrefix).trim.split("\\.").toList
      else Nil
    Maybe.fromOption(packageSegments.find(effective.contains)) match
      case Present(segment) =>
        val replacement = effective(segment)
        Present(
          finding.copy(
            severity = resolved.severity,
            message = s"forbidden package segment '$segment'; rename the complete segment to '$replacement'"
          )
        )
      case Absent => Absent
  end misspelledOutcome

  def globMatches(glob: String, path: String): Boolean =
    val pattern = globToRegex(glob)
    java.util.regex.Pattern.compile(pattern).matcher(path).matches()

  private def globToRegex(glob: String): String =
    val out = new StringBuilder
    var i   = 0
    while i < glob.length do
      val c = glob.charAt(i)
      if c == '*' && i + 1 < glob.length && glob.charAt(i + 1) == '*' then
        out.append(".*")
        i += 2
      else if c == '*' then
        out.append("[^/]*")
        i += 1
      else if c == '?' then
        out.append("[^/]")
        i += 1
      else
        out.append(java.util.regex.Pattern.quote(c.toString))
        i += 1
    out.toString
end ShapePlanFilter
