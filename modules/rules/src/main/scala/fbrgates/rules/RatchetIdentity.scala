package fbrgates.rules

import kyo.{Absent, Maybe, Present, Result}

enum KeyCapability derives CanEqual:
  case Stable
  case Unstable

object KeyCapability:

  def fromRender(value: String): Maybe[KeyCapability] =
    value match
      case "stable"   => Present(KeyCapability.Stable)
      case "unstable" => Present(KeyCapability.Unstable)
      case _          => Absent

  def render(capability: KeyCapability): String =
    capability match
      case KeyCapability.Stable   => "stable"
      case KeyCapability.Unstable => "unstable"

final case class KeyComponent(name: String, value: String) derives CanEqual:
  require(name.trim.nonEmpty, "key component name must be non-empty")
  require(value.nonEmpty, "key component value must be non-empty")

final case class SemanticIdentity(
    engine: EngineId,
    ruleId: String,
    module: String,
    components: List[KeyComponent]
) derives CanEqual:
  require(ruleId.trim.nonEmpty, "rule id must be non-empty")
  require(module.trim.nonEmpty, "module must be non-empty")
  require(components.nonEmpty, "semantic identity requires at least one component")
  require(
    components.map(_.name).distinct.size == components.size,
    "semantic identity component names must be distinct"
  )
  def copy(
      engine: EngineId = this.engine,
      ruleId: String = this.ruleId,
      module: String = this.module,
      components: List[KeyComponent] = this.components
  ): SemanticIdentity =
    SemanticIdentity(engine, ruleId, module, components)
end SemanticIdentity

object SemanticIdentity:

  def apply(
      engine: EngineId,
      ruleId: String,
      module: String,
      components: List[KeyComponent]
  ): SemanticIdentity =
    val sorted = components.sortBy { component => (component.name, component.value) }
    new SemanticIdentity(engine, ruleId, module, sorted)

enum EnrollmentError derives CanEqual:
  case UnenrollableDetector(engine: EngineId, ruleId: String)
  case MissingCapability(engine: EngineId, ruleId: String)
  case MissingIdentity(engine: EngineId, ruleId: String, module: String)
  case AmbiguousIdentity(identity: SemanticIdentity)
  case DuplicateIdentity(identity: SemanticIdentity)

  def code: String = this match
    case EnrollmentError.UnenrollableDetector(_, _) => "UNENROLLABLE_DETECTOR"
    case EnrollmentError.MissingCapability(_, _)    => "MISSING_CAPABILITY"
    case EnrollmentError.MissingIdentity(_, _, _)   => "MISSING_IDENTITY"
    case EnrollmentError.AmbiguousIdentity(_)       => "AMBIGUOUS_IDENTITY"
    case EnrollmentError.DuplicateIdentity(_)       => "DUPLICATE_IDENTITY"

  def message: String = this match
    case EnrollmentError.UnenrollableDetector(engine, ruleId) =>
      s"detector $ruleId in engine ${engine.render} has no stable key provider and cannot enroll"
    case EnrollmentError.MissingCapability(engine, ruleId) =>
      s"no key capability is registered for detector $ruleId in engine ${engine.render}"
    case EnrollmentError.MissingIdentity(engine, ruleId, module) =>
      s"stable key provider for detector $ruleId in engine ${engine.render} returned no identity for module $module"
    case EnrollmentError.AmbiguousIdentity(identity) =>
      s"ambiguous semantic identity ${identity.engine.render}:${identity.ruleId}@${identity.module}"
    case EnrollmentError.DuplicateIdentity(identity) =>
      s"duplicate semantic identity ${identity.engine.render}:${identity.ruleId}@${identity.module}"
end EnrollmentError

final case class IdentitySet private (entries: List[SemanticIdentity]):
  require(entries == entries.distinct, "identity set entries must be distinct")

object IdentitySet:

  def fromList(entries: List[SemanticIdentity]): Result[EnrollmentError, IdentitySet] =
    entries.groupMapReduce(identity => identity)(_ => 1)(_ + _) match
      case grouped if grouped.values.exists(_ > 1) =>
        val duplicate = grouped.collectFirst { case (identity, count) if count > 1 => identity }.get
        Result.fail(EnrollmentError.DuplicateIdentity(duplicate))
      case _ =>
        Result.succeed(IdentitySet.withSorted(entries))

  def canonicalize(entries: List[SemanticIdentity]): List[SemanticIdentity] =
    import scala.math.Ordering.Implicits.seqOrdering
    val componentLines: SemanticIdentity => List[String] = identity =>
      identity.components.map(component => s"${component.name}=${component.value}")
    entries.sortBy { identity =>
      (
        identity.engine.render,
        identity.ruleId,
        identity.module,
        componentLines(identity)
      )
    }

  def withSorted(entries: List[SemanticIdentity]): IdentitySet =
    new IdentitySet(canonicalize(entries))

  def empty: IdentitySet = new IdentitySet(Nil)
end IdentitySet

extension (identitySet: IdentitySet)
  def contains(identity: SemanticIdentity): Boolean = identitySet.entries.contains(identity)

  def size: Int = identitySet.entries.size

final case class EnrollableFinding(
    engine: EngineId,
    ruleId: String,
    module: String,
    identity: Maybe[SemanticIdentity]
)

enum CensusCompleteness derives CanEqual:
  case Complete
  case Incomplete

final case class RatchetComparison(
    newIdentities: List[SemanticIdentity],
    retained: List[SemanticIdentity],
    resolvedCandidates: List[SemanticIdentity]
)

object RatchetComparison:

  def compare(
      current: IdentitySet,
      baseline: IdentitySet,
      completeness: CensusCompleteness
  ): RatchetComparison =
    val newIdentities = current.entries.filterNot(baseline.contains)
    val retained      = current.entries.filter(baseline.contains)
    val resolvedCandidates =
      completeness match
        case CensusCompleteness.Complete   => baseline.entries.filterNot(current.contains)
        case CensusCompleteness.Incomplete => Nil
    RatchetComparison(newIdentities, retained, resolvedCandidates)

object IdentityEnrollment:

  def enroll(
      finding: EnrollableFinding,
      capabilities: Map[(EngineId, String), KeyCapability]
  ): Result[EnrollmentError, SemanticIdentity] =
    finding.identity match
      case Present(identity) =>
        if identity.engine != finding.engine || identity.ruleId != finding.ruleId ||
          identity.module != finding.module
        then Result.fail(EnrollmentError.AmbiguousIdentity(identity))
        else
          Maybe.fromOption(capabilities.get((finding.engine, finding.ruleId))) match
            case Present(KeyCapability.Stable) => Result.succeed(identity)
            case Present(KeyCapability.Unstable) =>
              Result.fail(EnrollmentError.UnenrollableDetector(finding.engine, finding.ruleId))
            case Absent =>
              Result.fail(EnrollmentError.MissingCapability(finding.engine, finding.ruleId))
      case Absent =>
        Maybe.fromOption(capabilities.get((finding.engine, finding.ruleId))) match
          case Present(KeyCapability.Stable) =>
            Result.fail(EnrollmentError.MissingIdentity(finding.engine, finding.ruleId, finding.module))
          case Present(KeyCapability.Unstable) =>
            Result.fail(EnrollmentError.UnenrollableDetector(finding.engine, finding.ruleId))
          case Absent =>
            Result.fail(EnrollmentError.MissingCapability(finding.engine, finding.ruleId))

  def allowsNew(
      comparison: RatchetComparison
  ): Boolean =
    comparison.newIdentities.isEmpty

  def enrollAll(
      findings: List[EnrollableFinding],
      capabilities: Map[(EngineId, String), KeyCapability]
  ): Result[EnrollmentError, IdentitySet] =
    val enrolled                        = findings.map(enroll(_, capabilities))
    var failure: Maybe[EnrollmentError] = Absent
    enrolled.foreach { result =>
      result match
        case Result.Failure(error) if failure.isEmpty => failure = Present(error)
        case _                                        => ()
    }
    failure match
      case Present(error) => Result.fail(error)
      case Absent =>
        val identities = enrolled.flatMap { result =>
          result match
            case Result.Success(identity) => List(identity)
            case _                        => Nil
        }
        identities.groupMapReduce(identity => identity)(_ => 1)(_ + _) match
          case grouped if grouped.values.exists(_ > 1) =>
            val colliding = grouped.collectFirst { case (identity, count) if count > 1 => identity }.get
            Result.fail(EnrollmentError.AmbiguousIdentity(colliding))
          case _ =>
            Result.succeed(IdentitySet.withSorted(identities))
  end enrollAll
end IdentityEnrollment
