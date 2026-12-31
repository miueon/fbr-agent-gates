package fbrgates.cli
import fbrgates.engine.EngineIdentity
import fbrgates.rules.RuleCorpus
import kyo.*

final case class CliOutcome(exitCode: Int, stdout: List[String], stderr: List[String])

final case class Command(
    name: String,
    summary: String,
    owningIssue: Maybe[String],
    handler: List[String] => CliOutcome < Async
)

object Commands:

  def versionLine: String =
    s"fbr-gates ${GateVersion.version}  ast-grep ${GateVersion.astGrepVersion}  rules ${RuleCorpus.hash}  engine ${EngineIdentity.name}"

  val version: Command = Command(
    "version",
    "print gate, engine and corpus identity",
    Absent,
    _ => Sync.defer(CliOutcome(ExitCodes.Clean, List(versionLine), Nil))
  )

  val shape: Command =
    Command("shape", "run the ast-grep shape rules", Absent, args => ShapeCommand.run(args))

  val javaLint: Command =
    Command("java-lint", "run the absorbed JavaLint engine", Absent, args => JavaLintCommand.run(args))

  val errorProne: Command =
    Command("error-prone", "run the absorbed Error Prone checks", Absent, args => ErrorProneCommand.run(args))

  val all: Command =
    Command("all", "run every gate and merge the findings", Absent, args => AllCommand.run(args))

  val rules: Command =
    Command("rules", "inspect and test the rule corpus", Absent, args => RulesCommand.run(args))

  val doctor: Command =
    Command("doctor", "report platform, engine and corpus health", Absent, args => DoctorCommand.run(args))

  val policy: Command =
    Command("policy", "resolve the project policy for this repository root", Absent, args => PolicyCommand.run(args))

  val ledger: Command = Command(
    "ledger",
    "census, enroll, prune and verify the project ratchet ledger",
    Absent,
    args => LedgerCommand.run(args)
  )

  val registry: List[Command] = List(version, shape, javaLint, errorProne, all, rules, doctor, policy, ledger)

  def find(name: String): Maybe[Command] = Maybe.fromOption(registry.find(_.name == name))
end Commands
