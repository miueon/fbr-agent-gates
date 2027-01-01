package fbrgates.cli

import com.mylocal.linter.{ConfiguredSeverity, JavaLintRuleBinding}
import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Maybe, Present}

object JavaLintPolicyAdapter:

  def bindingsFor(plan: ProjectPlan): Map[String, JavaLintRuleBinding] =
    plan.rules.toSeq.collect { case ((EngineId.JavaLint, ruleId), resolved) =>
      ruleId -> JavaLintRuleBinding(
        isEnabled = resolved.isEnabled,
        severity = Present(resolved.severity),
        include = resolved.include,
        exclude = resolved.exclude,
        staticPostfixes = staticPostfixesOf(resolved),
        containerOptionalPostfix = directiveOf(resolved, "optionalpostfix"),
        containerMapPostfix = directiveOf(resolved, "mappostfix"),
        pluralExceptions = pluralExceptionsOf(resolved),
        schedulerAccessors = schedulerAccessorsOf(resolved),
        forbiddenJavaSuffixes = forbiddenJavaSuffixesOf(resolved),
        forbiddenSerializedSuffixes = forbiddenSerializedSuffixesOf(resolved),
        auditGroups = auditGroupsOf(resolved),
        subcheckSeverities = subcheckSeveritiesOf(ruleId, resolved)
      )
    }.toMap
  end bindingsFor

  private def staticPostfixesOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("staticpostfixes"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words)
        case _                                 => Absent
      }

  private def directiveOf(resolved: ResolvedRule, key: String): Maybe[String] =
    Maybe
      .fromOption(resolved.options.get(key))
      .flatMap {
        case TypedOptionValue.Directive(value) => Present(value)
        case _                                 => Absent
      }

  private def pluralExceptionsOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("pluralexceptions"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words.map(_.toLowerCase))
        case _                                 => Absent
      }

  private def schedulerAccessorsOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("scheduleraccessors"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words)
        case _                                 => Absent
      }

  private def forbiddenJavaSuffixesOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("forbiddensuffixes"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words)
        case _                                 => Absent
      }

  private def forbiddenSerializedSuffixesOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("forbiddenserializedsuffixes"))
      .flatMap {
        case TypedOptionValue.Postfixes(words) => Present(words)
        case _                                 => Absent
      }

  private def auditGroupsOf(resolved: ResolvedRule): Maybe[List[(String, String)]] =
    Maybe
      .fromOption(resolved.options.get("auditgroups"))
      .flatMap {
        case TypedOptionValue.AuditGroups(groups) => Present(groups)
        case _                                    => Absent
      }

  private def configuredSeverityOf(severity: Severity): ConfiguredSeverity =
    severity match
      case Severity.Error   => ConfiguredSeverity.Error
      case Severity.Warning => ConfiguredSeverity.Warning
      case Severity.Info    => ConfiguredSeverity.Warning
      case Severity.Hint    => ConfiguredSeverity.Warning

  private def configuredSeverityOption(resolved: ResolvedRule, key: String): Maybe[ConfiguredSeverity] =
    directiveOf(resolved, key).flatMap { value =>
      value.toLowerCase match
        case "error"   => Present(ConfiguredSeverity.Error)
        case "warning" => Present(ConfiguredSeverity.Warning)
        case "off"     => Present(ConfiguredSeverity.Off)
        case _         => Absent
    }

  private def subcheckSeveritiesOf(ruleId: String, resolved: ResolvedRule): Map[String, ConfiguredSeverity] =
    val ruleSeverity = configuredSeverityOf(resolved.severity)
    val entries: List[(String, String, ConfiguredSeverity)] = ruleId match
      case "container-type-postfix-naming" =>
        List(
          ("optional", "optionalseverity", ruleSeverity),
          ("map", "mapseverity", ruleSeverity),
          ("collection", "collectionseverity", ConfiguredSeverity.Warning)
        )
      case "no-dto-plural-list-operation-drift" =>
        List(
          ("method", "methodseverity", ruleSeverity),
          ("dto", "dtoseverity", ruleSeverity),
          ("path", "pathseverity", ruleSeverity)
        )
      case "service-owner-naming-grammar" =>
        List(("static-namespace-missing-postfix", "staticnamespaceseverity", ConfiguredSeverity.Warning))
      case _ =>
        Nil
    entries.map { case (subcheck, key, default) =>
      subcheck -> configuredSeverityOption(resolved, key).getOrElse(default)
    }.toMap
  end subcheckSeveritiesOf
end JavaLintPolicyAdapter
