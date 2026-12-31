package fbrgates.cli

import kyo.{Maybe, Schema, Structure}

final case class RuleOverrideWire(
    enabled: Maybe[Boolean],
    severity: Maybe[String],
    include: Maybe[List[String]],
    exclude: Maybe[List[String]],
    options: Maybe[Map[String, Structure.Value]]
)

final case class ProjectPolicyWire(
    rules: Map[String, Map[String, RuleOverrideWire]]
)

object ProjectPolicyWire:
  given schema: Schema[ProjectPolicyWire] =
    Schema.derived[ProjectPolicyWire].omitNone.omitEmptyCollections

  given ruleOverrideSchema: Schema[RuleOverrideWire] =
    Schema.derived[RuleOverrideWire].omitNone.omitEmptyCollections
