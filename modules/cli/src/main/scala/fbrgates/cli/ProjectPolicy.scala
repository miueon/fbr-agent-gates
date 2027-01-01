package fbrgates.cli

import fbrgates.rules.{EngineId, LedgerStatus, RuleLedger, Severity}
import kyo.{Absent, Maybe, Present, Result, Structure}

import java.nio.file.{Files, Path}
import scala.collection.mutable.ListBuffer

enum RuleSelection:
  case Enabled, Disabled, Omitted

final case class ResolvedRule(
    engine: EngineId,
    ruleId: String,
    isEnabled: Boolean,
    severity: Severity,
    include: List[String],
    exclude: List[String],
    options: Map[String, TypedOptionValue]
)

final case class ProjectPlan(
    configFile: Maybe[Path],
    rules: Map[(EngineId, String), ResolvedRule]
)

enum TypedOptionValue:
  case Postfixes(words: Set[String])
  case Directive(value: String)
  case SegmentMap(entries: Map[String, String])
  case AuditGroups(groups: List[(String, String)])

final case class ProjectPolicyError(file: Path, key: String, message: String):
  def render: String = s"fbr-gates: invalid project policy in $file [${key}]: $message"

object ProjectPolicy:

  val configFileName: String = ".fbr-gates.json"

  def discoverRoot(start: Path): Path =
    RepoDiscovery.findRepoRoot(start)

  def resolve(start: Path): Result[ProjectPolicyError, ProjectPlan] =
    val root     = discoverRoot(start)
    val file     = root.resolve(configFileName)
    val packaged = packagedResolvedRules()
    if !Files.isRegularFile(file) then Result.succeed(ProjectPlan(Absent, packaged))
    else
      val text = new String(Files.readAllBytes(file), java.nio.charset.StandardCharsets.UTF_8)
      decode(file, text) match
        case Result.Failure(error) => Result.fail(error)
        case Result.Success(wire) =>
          merge(file, wire, packaged) match
            case Result.Failure(error) => Result.fail(error)
            case Result.Success(plan)  => Result.succeed(plan.copy(configFile = Present(file)))

  def selectionFor(plan: ProjectPlan, engine: EngineId, ruleId: String): RuleSelection =
    Maybe.fromOption(plan.rules.get((engine, ruleId))) match
      case Present(resolved) if resolved.isEnabled => RuleSelection.Enabled
      case Present(_)                              => RuleSelection.Disabled
      case Absent                                  => RuleSelection.Omitted

  def intersectSelection(plan: ProjectPlan, engine: EngineId, selected: Set[String]): Set[String] =
    if selected.isEmpty then plan.rules.collect { case ((e, id), r) if e == engine && r.isEnabled => id }.toSet
    else selected.filter(id => selectionFor(plan, engine, id) != RuleSelection.Disabled)

  // Present-aware intersection for engine filtering: restricts to rules
  // actually observed when a CLI selection is given, and never re-enables a
  // config-disabled rule (048 A2). Empty CLI selection keeps every enabled
  // observed rule.
  def intersectPlanSelection(
      plan: ProjectPlan,
      engine: EngineId,
      selected: Set[String],
      present: Set[String]
  ): Set[String] =
    if selected.isEmpty then present.filter(id => selectionFor(plan, engine, id) != RuleSelection.Disabled)
    else intersectSelection(plan, engine, selected).intersect(present)

  private def packagedResolvedRules(): Map[(EngineId, String), ResolvedRule] =
    RuleLedger.packagedRows() match
      case Present(rows) =>
        rows
          .filter(_.status == LedgerStatus.Live)
          .map(row =>
            (row.engine, row.ruleId) -> ResolvedRule(row.engine, row.ruleId, true, row.severity, Nil, Nil, Map.empty)
          )
          .toMap
      case Absent => Map.empty

  private def merge(
      file: Path,
      wire: ProjectPolicyWire,
      packaged: Map[(EngineId, String), ResolvedRule]
  ): Result[ProjectPolicyError, ProjectPlan] =
    val problems = ListBuffer.empty[ProjectPolicyError]
    val resolved = scala.collection.mutable.Map.empty[(EngineId, String), ResolvedRule].addAll(packaged)
    wire.rules.toSeq.sortBy(_._1).foreach { case (engineName, byRule) =>
      EngineId.fromRender(engineName) match
        case Absent =>
          problems += ProjectPolicyError(file, s"rules.$engineName", s"unknown engine '$engineName'")
        case Present(engine) =>
          byRule.toSeq.sortBy(_._1).foreach { case (ruleId, overrideWire) =>
            val key = s"rules.$engineName.$ruleId"
            Maybe.fromOption(packaged.get((engine, ruleId))) match
              case Absent =>
                val retired = retiredRuleIds(engine, ruleId)
                val message =
                  if retired then s"rule '$ruleId' is retired in engine $engineName and cannot be configured"
                  else s"unknown rule '$ruleId' in engine $engineName"
                problems += ProjectPolicyError(file, key, message)
              case Present(base) =>
                val validated = validateOverride(file, key, engine, ruleId, overrideWire)
                validated match
                  case Result.Failure(error) => problems += error
                  case Result.Success(next)  => resolved((engine, ruleId)) = next(base)
          }
    }
    if problems.nonEmpty then Result.fail(problems.head)
    else Result.succeed(ProjectPlan(Absent, resolved.toMap))
  end merge

  private def retiredRuleIds(engine: EngineId, ruleId: String): Boolean =
    RuleLedger.packagedRows() match
      case Present(rows) =>
        rows.exists(row => row.engine == engine && row.ruleId == ruleId && row.status == LedgerStatus.Retired)
      case Absent => false

  private def validateOverride(
      file: Path,
      key: String,
      engine: EngineId,
      ruleId: String,
      wire: RuleOverrideWire
  ): Result[ProjectPolicyError, ResolvedRule => ResolvedRule] =
    val enabledValue: Maybe[Boolean]      = wire.enabled
    val severityValue: Maybe[String]      = wire.severity
    val includeValue: Maybe[List[String]] = wire.include
    val excludeValue: Maybe[List[String]] = wire.exclude
    severityValue match
      case Present(raw) if Severity.fromRender(raw).isEmpty =>
        Result.fail(
          ProjectPolicyError(file, s"$key.severity", s"invalid severity '$raw' (expected error|warning|info|hint)")
        )
      case _ =>
        val badInclude = includeValue.flatMap(list => Maybe.fromOption(list.find(glob => !globValid(glob))))
        val badExclude = excludeValue.flatMap(list => Maybe.fromOption(list.find(glob => !globValid(glob))))
        if badInclude.isDefined then
          Result.fail(ProjectPolicyError(file, s"$key.include", s"invalid include glob '${badInclude.get}'"))
        else if badExclude.isDefined then
          Result.fail(ProjectPolicyError(file, s"$key.exclude", s"invalid exclude glob '${badExclude.get}'"))
        else if listedKeys(wire).exists(k => !supportedOptionKeys(engine).contains(k)) then
          val unsupported = listedKeys(wire).diff(supportedOptionKeys(engine)).head
          Result.fail(
            ProjectPolicyError(
              file,
              s"$key.$unsupported",
              s"option '$unsupported' is not supported for engine ${engine.render}"
            )
          )
        else
          typedOptions(file, key, engine, ruleId, wire.options) match
            case Result.Failure(error) => Result.fail(error)
            case Result.Success(typed) =>
              Result.succeed { base =>
                base.copy(
                  isEnabled = enabledValue.getOrElse(base.isEnabled),
                  severity = severityValue.flatMap(Severity.fromRender).getOrElse(base.severity),
                  include = includeValue.getOrElse(base.include),
                  exclude = excludeValue.getOrElse(base.exclude),
                  options = typed.getOrElse(base.options)
                )
              }
        end if
    end match
  end validateOverride

  private def typedOptions(
      file: Path,
      key: String,
      engine: EngineId,
      ruleId: String,
      options: Maybe[Map[String, Structure.Value]]
  ): Result[ProjectPolicyError, Maybe[Map[String, TypedOptionValue]]] =
    options match
      case Absent => Result.succeed(Absent)
      case Present(opts) =>
        val converted                          = scala.collection.mutable.Map.empty[String, TypedOptionValue]
        var failure: Maybe[ProjectPolicyError] = Absent
        opts.toSeq.sortBy(_._1).foreach { case (rawKey, value) =>
          if failure.isEmpty then
            typedOption(file, s"$key.options.$rawKey", engine, ruleId, rawKey, value) match
              case Result.Failure(error) => failure = Present(error)
              case Result.Success(typed) => converted(rawKey.trim.toLowerCase) = typed
        }
        failure match
          case Present(error) => Result.fail(error)
          case Absent         => Result.succeed(Present(converted.toMap))
    end match
  end typedOptions

  private val containerNamingRuleId                = "container-type-postfix-naming"
  private val dtoPluralDriftRuleId                 = "no-dto-plural-list-operation-drift"
  private val schedulerJobRuleId                   = "scheduler-job-must-be-named-class"
  private val serviceNamingRuleId                  = "service-owner-naming-grammar"
  private val messageContractRuleId                = "shape-kafka-impl-forbid-message-contract-definitions"
  private val misspelledSegmentRuleId              = "shape-forbid-misspelled-package-segment"
  private val deterministicSchemaRuleId            = "deterministic-schema-style"
  private val severityDirectiveValues: Set[String] = Set("error", "warning", "off")

  private def typedOption(
      file: Path,
      key: String,
      engine: EngineId,
      ruleId: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    rawKey.trim.toLowerCase match
      case "staticpostfixes" =>
        staticPostfixesOption(file, key, engine, ruleId, rawKey, value)
      case "optionalpostfix" | "mappostfix" =>
        directiveOption(
          file,
          key,
          engine,
          ruleId,
          rawKey,
          value,
          containerNamingRuleId,
          word => word.matches("[A-Za-z][A-Za-z0-9]*"),
          s"option '$rawKey' must be an identifier-shaped postfix"
        )
      case "optionalseverity" | "mapseverity" | "collectionseverity" =>
        directiveOption(
          file,
          key,
          engine,
          ruleId,
          rawKey,
          value,
          containerNamingRuleId,
          word => severityDirectiveValues.contains(word.toLowerCase),
          s"option '$rawKey' must be one of error, warning, off"
        )
      case "methodseverity" | "dtoseverity" | "pathseverity" =>
        directiveOption(
          file,
          key,
          engine,
          ruleId,
          rawKey,
          value,
          dtoPluralDriftRuleId,
          word => severityDirectiveValues.contains(word.toLowerCase),
          s"option '$rawKey' must be one of error, warning, off"
        )
      case "staticnamespaceseverity" =>
        directiveOption(
          file,
          key,
          engine,
          ruleId,
          rawKey,
          value,
          serviceNamingRuleId,
          word => severityDirectiveValues.contains(word.toLowerCase),
          s"option '$rawKey' must be one of error, warning, off"
        )
      case "pluralexceptions" =>
        if ruleId != containerNamingRuleId && ruleId != dtoPluralDriftRuleId then
          Result.fail(
            ProjectPolicyError(
              file,
              key,
              s"option '$rawKey' applies only to $containerNamingRuleId and $dtoPluralDriftRuleId"
            )
          )
        else wordListOption(file, key, rawKey, value)
      case "scheduleraccessors" =>
        if ruleId != schedulerJobRuleId then
          Result.fail(
            ProjectPolicyError(
              file,
              key,
              s"option '$rawKey' applies only to $schedulerJobRuleId"
            )
          )
        else wordListOption(file, key, rawKey, value)
      case "forbiddensuffixes" | "forbiddenserializedsuffixes" =>
        if ruleId != deterministicSchemaRuleId then
          Result.fail(
            ProjectPolicyError(file, key, s"option '$rawKey' applies only to $deterministicSchemaRuleId")
          )
        else suffixListOption(file, key, rawKey, value)
      case "auditgroups" =>
        if ruleId != deterministicSchemaRuleId then
          Result.fail(
            ProjectPolicyError(file, key, s"option '$rawKey' applies only to $deterministicSchemaRuleId")
          )
        else auditGroupsOption(file, key, rawKey, value)
      case "implscope" =>
        if ruleId != messageContractRuleId then
          Result.fail(
            ProjectPolicyError(
              file,
              key,
              s"option '$rawKey' applies only to $messageContractRuleId"
            )
          )
        else wordListOption(file, key, rawKey, value)
      case "forbiddensegments" =>
        if ruleId != misspelledSegmentRuleId then
          Result.fail(
            ProjectPolicyError(
              file,
              key,
              s"option '$rawKey' applies only to $misspelledSegmentRuleId"
            )
          )
        else segmentMapOption(file, key, rawKey, value)
      case _ =>
        Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' has no typed binding for engine ${engine.render}"))
    end match
  end typedOption

  private def directiveOption(
      file: Path,
      key: String,
      engine: EngineId,
      ruleId: String,
      rawKey: String,
      value: Structure.Value,
      requiredRuleId: String,
      isValid: String => Boolean,
      invalidMessage: String
  ): Result[ProjectPolicyError, TypedOptionValue] =
    if engine != EngineId.JavaLint then
      Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' is not supported for engine ${engine.render}"))
    else if ruleId != requiredRuleId then
      Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' applies only to $requiredRuleId"))
    else
      value match
        case Structure.Value.Str(word) if isValid(word) =>
          Result.succeed(TypedOptionValue.Directive(word))
        case Structure.Value.Str(_) =>
          Result.fail(ProjectPolicyError(file, key, invalidMessage))
        case _ =>
          Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' must be a string"))
      end match
    end if
  end directiveOption

  private def wordListOption(
      file: Path,
      key: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    value match
      case Structure.Value.Sequence(elements) =>
        val words = elements.toList.map {
          case Structure.Value.Str(word) => Present(word)
          case _                         => Absent: Maybe[String]
        }
        if words.exists(_.isEmpty) then
          Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' entries must be strings"))
        else
          val vocab = words.flatMap(_.toList).toSet
          if vocab.exists(word => !word.matches("[A-Za-z][A-Za-z0-9]*")) then
            Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' entries must be identifier-shaped words"))
          else Result.succeed(TypedOptionValue.Postfixes(vocab))
      case _ =>
        Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' must be an array of strings"))
    end match
  end wordListOption

  private def suffixListOption(
      file: Path,
      key: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    value match
      case Structure.Value.Sequence(elements) =>
        val words = elements.toList.map {
          case Structure.Value.Str(word) => Present(word)
          case _                         => Absent: Maybe[String]
        }
        if words.exists(_.isEmpty) then
          Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' entries must be strings"))
        else
          val vocab = words.flatMap(_.toList).toSet
          if vocab.exists(word => !word.matches("_?[A-Za-z][A-Za-z0-9]*")) then
            Result.fail(
              ProjectPolicyError(file, key, s"option '$rawKey' entries must be suffix-shaped words")
            )
          else Result.succeed(TypedOptionValue.Postfixes(vocab))
      case _ =>
        Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' must be an array of strings"))
    end match
  end suffixListOption

  private def auditGroupsOption(
      file: Path,
      key: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    value match
      case Structure.Value.Sequence(elements) =>
        val groups = elements.toList.map {
          case Structure.Value.Sequence(pair) =>
            val members = pair.toList.map {
              case Structure.Value.Str(word) => Present(word)
              case _                         => Absent: Maybe[String]
            }
            if members.exists(_.isEmpty) then Absent: Maybe[(String, String)]
            else
              members.flatMap(_.toList) match
                case List(byName, timeName) => Present((byName, timeName))
                case _                      => Absent
              end match
          case _ => Absent: Maybe[(String, String)]
        }
        if groups.exists(_.isEmpty) then
          Result.fail(
            ProjectPolicyError(
              file,
              key,
              s"option '$rawKey' entries must be two-string arrays [by, time] of identifier-shaped words"
            )
          )
        else
          val pairs = groups.flatMap(_.toList)
          if pairs.isEmpty then
            Result.fail(
              ProjectPolicyError(file, key, s"option '$rawKey' must contain at least one audit group")
            )
          else
            val names = pairs.flatMap(pair => List(pair._1, pair._2)).toSet
            if names.exists(name => !name.matches("[a-z][A-Za-z0-9]*")) then
              Result.fail(
                ProjectPolicyError(
                  file,
                  key,
                  s"option '$rawKey' entries must be two-string arrays [by, time] of identifier-shaped words"
                )
              )
            else Result.succeed(TypedOptionValue.AuditGroups(pairs))
          end if
        end if
      case _ =>
        Result.fail(
          ProjectPolicyError(file, key, s"option '$rawKey' must be an array of two-string arrays")
        )
    end match
  end auditGroupsOption

  private def segmentMapOption(
      file: Path,
      key: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    val rawPairs: Maybe[List[(Structure.Value, Structure.Value)]] = value match
      case Structure.Value.Record(fields) => Present(fields.toList.map { case (k, v) => (Structure.Value.Str(k), v) })
      case Structure.Value.MapEntries(es) => Present(es.toList)
      case _                              => Absent
    rawPairs match
      case Absent =>
        Result.fail(
          ProjectPolicyError(file, key, s"option '$rawKey' must be an object mapping segment to replacement")
        )
      case Present(pairs) =>
        val entries = pairs.map {
          case (Structure.Value.Str(k), Structure.Value.Str(v)) => Present(k -> v)
          case _                                                => Absent: Maybe[(String, String)]
        }
        if entries.exists(_.isEmpty) then
          Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' values must be strings"))
        else
          val map = entries.flatMap(_.toList).toMap
          if map.exists { case (k, v) =>
              !k.matches("[A-Za-z][A-Za-z0-9]*") || !v.matches("[A-Za-z][A-Za-z0-9]*")
            }
          then
            Result.fail(
              ProjectPolicyError(file, key, s"option '$rawKey' entries must be identifier-shaped words")
            )
          else Result.succeed(TypedOptionValue.SegmentMap(map))
    end match
  end segmentMapOption

  private def staticPostfixesOption(
      file: Path,
      key: String,
      engine: EngineId,
      ruleId: String,
      rawKey: String,
      value: Structure.Value
  ): Result[ProjectPolicyError, TypedOptionValue] =
    if engine != EngineId.JavaLint then
      Result.fail(ProjectPolicyError(file, key, s"option '$rawKey' is not supported for engine ${engine.render}"))
    else if ruleId != "service-owner-naming-grammar" then
      Result.fail(
        ProjectPolicyError(file, key, "option 'staticPostfixes' applies only to service-owner-naming-grammar")
      )
    else
      value match
        case Structure.Value.Sequence(elements) =>
          val words = elements.toList.map {
            case Structure.Value.Str(word) => Present(word)
            case _                         => Absent: Maybe[String]
          }
          if words.exists(_.isEmpty) then
            Result.fail(ProjectPolicyError(file, key, "option 'staticPostfixes' entries must be strings"))
          else
            val vocab = words.flatMap(_.toList).toSet
            if vocab.isEmpty then
              Result.fail(ProjectPolicyError(file, key, "option 'staticPostfixes' vocabulary must be non-empty"))
            else if vocab.exists(word => !word.matches("[A-Za-z][A-Za-z0-9]*")) then
              Result.fail(
                ProjectPolicyError(file, key, "option 'staticPostfixes' entries must be identifier-shaped postfixes")
              )
            else Result.succeed(TypedOptionValue.Postfixes(vocab))
        case _ =>
          Result.fail(ProjectPolicyError(file, key, "option 'staticPostfixes' must be an array of strings"))
      end match
    end if
  end staticPostfixesOption

  private def listedKeys(wire: RuleOverrideWire): Set[String] =
    val keys = scala.collection.mutable.Set.empty[String]
    if wire.enabled.isDefined then keys += "enabled"
    if wire.severity.isDefined then keys += "severity"
    if wire.include.isDefined then keys += "include"
    if wire.exclude.isDefined then keys += "exclude"
    wire.options.foreach { opts =>
      normalisedOptionKeys(opts).foreach(k => keys += k)
    }
    keys.toSet

  private def normalisedOptionKeys(opts: Map[String, Structure.Value]): Set[String] =
    opts.keys.map(_.trim.toLowerCase).toSet

  private def supportedOptionKeys(engine: EngineId): Set[String] =
    engine match
      case EngineId.AstGrep =>
        Set("enabled", "severity", "include", "exclude", "implscope", "forbiddensegments")
      case EngineId.JavaLint =>
        Set(
          "enabled",
          "severity",
          "include",
          "exclude",
          "staticpostfixes",
          "optionalpostfix",
          "mappostfix",
          "optionalseverity",
          "mapseverity",
          "collectionseverity",
          "methodseverity",
          "dtoseverity",
          "pathseverity",
          "pluralexceptions",
          "scheduleraccessors",
          "staticnamespaceseverity",
          "forbiddensuffixes",
          "forbiddenserializedsuffixes",
          "auditgroups"
        )
      case EngineId.ErrorProne => Set("enabled", "severity", "include", "exclude")

  private def globValid(glob: String): Boolean =
    glob.trim.nonEmpty && !glob.contains("\\") && !glob
      .split("/")
      .exists(segment => segment == ".." || segment.contains("**") && segment != "**")

  private def decode(file: Path, text: String): Result[ProjectPolicyError, ProjectPolicyWire] =
    JsonSupport.rejectDuplicateKeys(file, text) match
      case Result.Failure(error) => Result.fail(error)
      case Result.Success(_) =>
        JsonSupport.rejectUnknownFields(file, text) match
          case Result.Failure(error) => Result.fail(error)
          case Result.Success(_)     => decodeWire(file, text)

  private def decodeWire(file: Path, text: String): Result[ProjectPolicyError, ProjectPolicyWire] =
    val trimmed = text.trim
    if trimmed.isEmpty then
      Result.fail(
        ProjectPolicyError(file, "<file>", "config file is empty (malformed JSON); use {} or remove the file")
      )
    else if trimmed == "{}" || trimmed == "{ }" then Result.succeed(ProjectPolicyWire(Map.empty))
    else
      kyo.Json.decode[ProjectPolicyWire](text, maxDepth = 16) match
        case kyo.Result.Success(wire) => Result.succeed(wire)
        case kyo.Result.Failure(ex) =>
          val detail = ex.getMessage
          if detail != null && detail.contains("Unknown field") then
            val keyHint = unknownFieldKey(detail)
            Result.fail(ProjectPolicyError(file, keyHint, s"unknown field: ${detail}"))
          else Result.fail(ProjectPolicyError(file, "<file>", s"malformed JSON: ${detail}"))
        case kyo.Result.Panic(t) => throw t

  private def unknownFieldKey(detail: String): String =
    val marker = "'"
    val start  = detail.indexOf(marker)
    if start >= 0 then
      val end = detail.indexOf(marker, start + 1)
      if end > start then detail.substring(start + 1, end) else "<file>"
    else "<file>"
end ProjectPolicy
