package fbrgates.cli

import fbrgates.engine.EngineIdentity
import fbrgates.rules.RuleCorpus

final case class CliOutcome(exitCode: Int, stdout: List[String], stderr: List[String])

final case class Command(
    name: String,
    summary: String,
    owningIssue: Option[String],
    handler: List[String] => CliOutcome,
)

object Commands:

  def versionLine: String =
    s"fbr-gates ${GateVersion.version}  ast-grep ${GateVersion.astGrepVersion}  rules ${RuleCorpus.hash}  engine ${EngineIdentity.name}"

  private def stub(name: String, issue: String): List[String] => CliOutcome =
    _ =>
      CliOutcome(
        ExitCodes.EngineUnavailable,
        Nil,
        List(s"fbr-gates: $name is not available in this build (issue $issue)"),
      )

  val version: Command = Command(
    "version",
    "print gate, engine and corpus identity",
    None,
    _ => CliOutcome(ExitCodes.Clean, List(versionLine), Nil),
  )

  val shape: Command =
    Command("shape", "run the ast-grep shape rules", None, args => ShapeCommand.run(args))

  val javaLint: Command =
    Command("java-lint", "run the absorbed JavaLint engine", None, args => JavaLintCommand.run(args))

  val errorProne: Command =
    Command("error-prone", "run the absorbed Error Prone checks", None, args => ErrorProneCommand.run(args))

  val all: Command =
    Command("all", "run every gate and merge the findings", Some("013"), stub("all", "013"))

  val rules: Command =
    Command("rules", "inspect and test the rule corpus", Some("013"), stub("rules", "013"))

  val doctor: Command =
    Command("doctor", "report platform, engine and corpus health", None, args => DoctorCommand.run(args))

  val registry: List[Command] = List(version, shape, javaLint, errorProne, all, rules, doctor)

  def find(name: String): Option[Command] = registry.find(_.name == name)
