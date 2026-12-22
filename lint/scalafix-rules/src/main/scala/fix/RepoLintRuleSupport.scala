package fix

import metaconfig.Configured

import java.nio.file.FileSystems
import java.nio.file.Path
import java.nio.file.Paths
import scala.meta.Input
import scala.meta.Mod
import scala.meta.Term
import scala.util.Try
import scalafix.lint.LintSeverity
import scalafix.v1.SyntacticDocument

private[fix] object RepoLintRuleSupport {

  def severityFromString(ruleName: String, raw: String): Configured[LintSeverity] =
    raw.trim.toLowerCase match {
      case "warning" => Configured.ok(LintSeverity.Warning)
      case "error"   => Configured.ok(LintSeverity.Error)
      case other     => Configured.error(s"Unknown $ruleName.severity: $other (expected: warning|error)")
    }

  def severityUnsafe(raw: String): LintSeverity =
    raw.trim.toLowerCase match {
      case "error" => LintSeverity.Error
      case _       => LintSeverity.Warning
    }

  def docPath(doc: SyntacticDocument): Option[Path] =
    inputPath(doc.input)

  def inputPath(input: Input): Option[Path] =
    input match {
      case Input.File(path, _) =>
        Try(Paths.get(path.toString)).toOption
      case Input.VirtualFile(path, _) =>
        Try(Paths.get(path)).toOption
      case _ =>
        None
    }

  def isExcluded(pathOpt: Option[Path], patterns: List[String]): Boolean =
    pathOpt.exists { path =>
      patterns.exists { raw =>
        matchesPattern(raw, path)
      }
    }

  def normalizedPathString(pathOpt: Option[Path]): String =
    pathOpt.fold("")(_.toString.replace('\\', '/'))

  def pathContains(pathOpt: Option[Path], needle: String): Boolean =
    normalizedPathString(pathOpt).contains(needle) ||
      normalizedPathString(pathOpt).contains(needle.stripPrefix("/"))

  def isTestPath(pathOpt: Option[Path]): Boolean =
    pathContains(pathOpt, "/src/test/") ||
      pathContains(pathOpt, "/src/it/")

  def isAppEntrypointPath(pathOpt: Option[Path]): Boolean = {
    val path = normalizedPathString(pathOpt)
    path.endsWith("App.scala") || path.endsWith("Main.scala")
  }

  def isExamplePath(pathOpt: Option[Path]): Boolean =
    pathContains(pathOpt, "/examples/") ||
      pathContains(pathOpt, "/demo/") ||
      pathContains(pathOpt, "/legacy/")

  def isSharedPath(pathOpt: Option[Path]): Boolean =
    pathContains(pathOpt, "/modules/liuyao-cli/src/main/scala/workshop/liuyao/")

  def isCliPath(pathOpt: Option[Path]): Boolean =
    pathContains(pathOpt, "/modules/liuyao-cli/")

  def isFrontendPath(pathOpt: Option[Path]): Boolean =
    pathContains(pathOpt, "/modules/frontend/")

  def isVisible(mods: List[Mod]): Boolean =
    !mods.exists {
      case _: Mod.Private   => true
      case _: Mod.Protected => true
      case _                => false
    }

  def isPrivate(mods: List[Mod]): Boolean =
    mods.exists {
      case _: Mod.Private => true
      case _              => false
    }

  def stripSingleExprBlock(term: Term): Term =
    term match {
      case Term.Block((expr: Term) :: Nil) =>
        stripSingleExprBlock(expr)
      case other =>
        other
    }

  def forwardedCall(term: Term): Option[(Term.Select, List[Term])] = {
    def loop(current: Term, acc: List[Term]): Option[(Term.Select, List[Term])] =
      current match {
        case apply: Term.Apply =>
          loop(apply.fun, acc ::: apply.argClause.values)
        case applyType: Term.ApplyType =>
          loop(applyType.fun, acc)
        case select @ Term.Select(_: Term.This, _) =>
          None
        case select: Term.Select =>
          Some(select -> acc)
        case _ =>
          None
      }

    loop(stripSingleExprBlock(term), Nil)
  }

  def forwardsParamsDirectly(args: List[Term], paramNames: List[String]): Boolean =
    args.flatMap(forwardedArgName) == paramNames

  private def forwardedArgName(term: Term): Option[String] =
    term match {
      case Term.Name(name) =>
        Some(name)
      case Term.Assign(Term.Name(name), Term.Name(value)) if name == value =>
        Some(name)
      case _ =>
        None
    }

  def matchesPattern(raw: String, path: Path): Boolean = {
    val asString = path.toString
    if (raw.startsWith("glob:")) matchesGlob(raw, path)
    else asString.contains(raw)
  }

  private def matchesGlob(glob: String, path: Path): Boolean =
    Try(FileSystems.getDefault.getPathMatcher(glob).matches(path)).getOrElse(false)
}
