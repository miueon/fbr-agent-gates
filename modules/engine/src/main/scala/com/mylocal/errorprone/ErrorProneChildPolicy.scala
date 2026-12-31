package com.mylocal.errorprone

import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present, Result}

import java.nio.charset.StandardCharsets
import java.util.Base64

final case class ErrorProneChildRule(
    ruleId: String,
    isEnabled: Boolean,
    severity: Severity,
    include: List[String],
    exclude: List[String]
)

final case class ErrorProneChildPlan(
    rules: List[ErrorProneChildRule]
)

enum ErrorProneChildPolicyError derives CanEqual:
  case MissingPayload
  case MalformedPayload(detail: String)
  case UnsupportedVersion(found: String)
  case IncompleteRuleSet(missing: List[String])
  case UnknownRuleId(ruleId: String)
  case DuplicateRuleId(ruleId: String)

  def code: String = this match
    case ErrorProneChildPolicyError.MissingPayload        => "EP_CHILD_PLAN_MISSING"
    case ErrorProneChildPolicyError.MalformedPayload(_)   => "EP_CHILD_PLAN_MALFORMED"
    case ErrorProneChildPolicyError.UnsupportedVersion(_) => "EP_CHILD_PLAN_UNSUPPORTED_VERSION"
    case ErrorProneChildPolicyError.IncompleteRuleSet(_)  => "EP_CHILD_PLAN_INCOMPLETE_RULE_SET"
    case ErrorProneChildPolicyError.UnknownRuleId(_)      => "EP_CHILD_PLAN_UNKNOWN_RULE"
    case ErrorProneChildPolicyError.DuplicateRuleId(_)    => "EP_CHILD_PLAN_DUPLICATE_RULE"

  def message: String = this match
    case ErrorProneChildPolicyError.MissingPayload =>
      "error-prone child plan payload is missing (lost parent plan); refusing to scan"
    case ErrorProneChildPolicyError.MalformedPayload(detail) =>
      s"malformed error-prone child plan payload: $detail"
    case ErrorProneChildPolicyError.UnsupportedVersion(found) =>
      s"unsupported error-prone child plan version: $found"
    case ErrorProneChildPolicyError.IncompleteRuleSet(missing) =>
      s"error-prone child plan is incomplete; missing rules: ${missing.mkString(", ")}"
    case ErrorProneChildPolicyError.UnknownRuleId(ruleId) =>
      s"error-prone child plan names unknown rule id: $ruleId"
    case ErrorProneChildPolicyError.DuplicateRuleId(ruleId) =>
      s"error-prone child plan repeats rule id: $ruleId"
end ErrorProneChildPolicyError

object ErrorProneChildPolicy:

  val version: String             = "ep-child/v2"
  val environmentVariable: String = "FBR_GATES_EP_CHILD_PLAN_B64"

  def fromResolvedRules(
      resolved: Seq[(String, ErrorProneChildRule)]
  ): ErrorProneChildPlan =
    val rules = resolved.map(_._2).sortBy(_.ruleId).toList
    ErrorProneChildPlan(rules)

  def encode(plan: ErrorProneChildPlan): String =
    val ruleLines = plan.rules.sortBy(_.ruleId).map { rule =>
      List(
        base64(rule.ruleId),
        if rule.isEnabled then "1" else "0",
        rule.severity.render,
        rule.include.map(base64).mkString(","),
        rule.exclude.map(base64).mkString(",")
      ).mkString(" ")
    }
    (version :: ruleLines).mkString("\n")

  def decode(
      text: String,
      catalogRuleIds: Set[String]
  ): Result[ErrorProneChildPolicyError, ErrorProneChildPlan] =
    if text.trim.isEmpty then Result.fail(ErrorProneChildPolicyError.MalformedPayload("empty payload"))
    else
      val lines = text.split("\n", -1).toList
      lines match
        case Nil =>
          Result.fail(ErrorProneChildPolicyError.MalformedPayload("empty payload"))
        case first :: _ if first != version =>
          Result.fail(ErrorProneChildPolicyError.UnsupportedVersion(first))
        case _ :: rest =>
          if rest.isEmpty then Result.fail(ErrorProneChildPolicyError.IncompleteRuleSet(catalogRuleIds.toList.sorted))
          else decodeRows(rest, catalogRuleIds)
      end match
  end decode

  private def decodeRows(
      lines: List[String],
      catalogRuleIds: Set[String]
  ): Result[ErrorProneChildPolicyError, ErrorProneChildPlan] =
    var failure: Maybe[ErrorProneChildPolicyError] = Absent
    val rules                                      = scala.collection.mutable.ListBuffer.empty[ErrorProneChildRule]
    lines.foreach { line =>
      if failure.isEmpty then
        val parsed = parseRow(line, catalogRuleIds)
        parsed match
          case Result.Success(rule) =>
            if rules.exists(_.ruleId == rule.ruleId) then
              failure = Present(ErrorProneChildPolicyError.DuplicateRuleId(rule.ruleId))
            else rules += rule
          case Result.Failure(error) => failure = Present(error)
      end if
    }
    failure match
      case Present(error) => Result.fail(error)
      case Absent =>
        val present = rules.map(_.ruleId).toSet
        val missing = catalogRuleIds.diff(present).toList.sorted
        if missing.isEmpty then Result.succeed(ErrorProneChildPlan(rules.toList))
        else Result.fail(ErrorProneChildPolicyError.IncompleteRuleSet(missing))
    end match
  end decodeRows

  private def parseRow(
      line: String,
      catalogRuleIds: Set[String]
  ): Result[ErrorProneChildPolicyError, ErrorProneChildRule] =
    line.split(" ", -1).toList match
      case List(ruleIdB64, enabled, severity, include, exclude) =>
        val fields =
          for
            ruleId <- unbase64(ruleIdB64)
            sev    <- Severity.fromRender(severity)
            inc    <- sequence(include)
            exc    <- sequence(exclude)
          yield (ruleId, sev, inc, exc)
        fields match
          case Absent =>
            Result.fail(ErrorProneChildPolicyError.MalformedPayload(s"malformed row: $line"))
          case Present((ruleId, sev, inc, exc)) =>
            if enabled == "0" || enabled == "1" then
              if catalogRuleIds.contains(ruleId) then
                Result.succeed(ErrorProneChildRule(ruleId, enabled == "1", sev, inc, exc))
              else Result.fail(ErrorProneChildPolicyError.UnknownRuleId(ruleId))
            else
              Result.fail(
                ErrorProneChildPolicyError.MalformedPayload(
                  s"enabled token must be exactly 0 or 1, got '$enabled' in row: $line"
                )
              )
      case _ =>
        Result.fail(ErrorProneChildPolicyError.MalformedPayload(s"malformed row: $line"))
  end parseRow

  def globMatches(pattern: String, value: String): Boolean =
    val segments = pattern.split("/", -1).toList
    val body = segments.zipWithIndex.map { case (segment, index) =>
      val separator = if index == 0 then "" else "[/\\\\]"
      if segment == "**" then
        if index == 0 && segments.size > 1 then "(?:.*/)?"
        else if index == segments.size - 1 then separator + ".*"
        else "(?:.*/)?"
      else
        val sep = if index == 1 && segments.head == "**" then "" else separator
        sep + segment.flatMap {
          case '*' => ".*"
          case '?' => "."
          case c   => java.util.regex.Pattern.quote(c.toString)
        }
    }.mkString
    java.util.regex.Pattern.compile("^" + body + "$").matcher(value).matches()

  def inScope(rule: ErrorProneChildRule, sourcePath: String): Boolean =
    val excluded = rule.exclude.exists(glob => globMatches(glob, sourcePath))
    val included = rule.include.isEmpty || rule.include.exists(glob => globMatches(glob, sourcePath))
    included && !excluded

  private def sequence(value: String): Maybe[List[String]] =
    if value.isEmpty then Present(Nil)
    else
      val decoded = value.split(",", -1).map(unbase64).toList
      if decoded.exists(_.isEmpty) then Absent else Present(decoded.flatMap(_.toList))

  private def base64(value: String): String =
    Base64.getEncoder.encodeToString(value.getBytes(StandardCharsets.UTF_8))

  private def unbase64(value: String): Maybe[String] =
    Result
      .catching[Throwable](Base64.getDecoder.decode(value))
      .toMaybe
      .map(bytes => new String(bytes, StandardCharsets.UTF_8))
end ErrorProneChildPolicy
