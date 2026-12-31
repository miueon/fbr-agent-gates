package fbrgates.cli

import com.mylocal.linter.JavaLintRuleBinding
import fbrgates.rules.EngineId
import kyo.{Maybe, Present}

object JavaLintPolicyAdapter:

  def bindingsFor(plan: ProjectPlan): Map[String, JavaLintRuleBinding] =
    plan.rules.toSeq.collect { case ((EngineId.JavaLint, ruleId), resolved) =>
      ruleId -> JavaLintRuleBinding(
        isEnabled = resolved.isEnabled,
        severity = Present(resolved.severity),
        include = resolved.include,
        exclude = resolved.exclude,
        staticPostfixes = staticPostfixesOf(resolved)
      )
    }.toMap
  end bindingsFor

  private def staticPostfixesOf(resolved: ResolvedRule): Maybe[Set[String]] =
    Maybe
      .fromOption(resolved.options.get("staticpostfixes"))
      .flatMap { case TypedOptionValue.Postfixes(words) =>
        Present(words)
      }
end JavaLintPolicyAdapter
