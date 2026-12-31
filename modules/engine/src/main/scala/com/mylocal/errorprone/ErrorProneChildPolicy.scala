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
  case MalformedPayload(detail: String)
  case UnsupportedVersion(found: String)

  def code: String = this match
    case ErrorProneChildPolicyError.MalformedPayload(_)   => "EP_CHILD_PLAN_MALFORMED"
    case ErrorProneChildPolicyError.UnsupportedVersion(_) => "EP_CHILD_PLAN_UNSUPPORTED_VERSION"

  def message: String = this match
    case ErrorProneChildPolicyError.MalformedPayload(detail) =>
      s"malformed error-prone child plan payload: $detail"
    case ErrorProneChildPolicyError.UnsupportedVersion(found) =>
      s"unsupported error-prone child plan version: $found"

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

  def decode(text: String): Result[ErrorProneChildPolicyError, ErrorProneChildPlan] =
    val lines = text.split("\n", -1).toList
    lines match
      case Nil =>
        Result.fail(ErrorProneChildPolicyError.MalformedPayload("empty payload"))
      case first :: _ if first != version =>
        Result.fail(ErrorProneChildPolicyError.UnsupportedVersion(first))
      case _ :: rest =>
        var failure: Maybe[String] = Absent
        val rules                  = scala.collection.mutable.ListBuffer.empty[ErrorProneChildRule]
        rest.foreach { line =>
          if failure.isEmpty then
            line.split(" ", -1).toList match
              case List(ruleIdB64, enabled, severity, include, exclude) =>
                val parsed =
                  for
                    ruleId <- unbase64(ruleIdB64)
                    sev    <- Severity.fromRender(severity)
                    inc    <- sequence(include)
                    exc    <- sequence(exclude)
                  yield ErrorProneChildRule(ruleId, enabled == "1", sev, inc, exc)
                parsed match
                  case Present(rule) => rules += rule
                  case Absent        => failure = Present(s"malformed error-prone child policy rule: $line")
              case _ =>
                failure = Present(s"malformed error-prone child policy rule: $line")
        }
        failure match
          case Present(message) => Result.fail(ErrorProneChildPolicyError.MalformedPayload(message))
          case Absent           => Result.succeed(ErrorProneChildPlan(rules.toList))
    end match
  end decode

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
