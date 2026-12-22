package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import scala.annotation.tailrec
import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1._

final case class NoStdlibOptionEitherConfig(
  severity: String,
  excludePaths: List[String]
)

object NoStdlibOptionEitherConfig {
  val default: NoStdlibOptionEitherConfig =
    NoStdlibOptionEitherConfig(
      severity = "error",
      excludePaths = List(
        "glob:**/src_managed/**",
        "glob:**/src/test/**"
      )
    )

  implicit val surface: Surface[NoStdlibOptionEitherConfig] =
    metaconfig.generic.deriveSurface[NoStdlibOptionEitherConfig]

  implicit val decoder: ConfDecoder[NoStdlibOptionEitherConfig] =
    metaconfig.generic.deriveDecoder(default)
}

/** Symbol-aware ban on the stdlib Option/Either families (operator style ruling 2026-10-29;
  * issue 1936). Occurrences are matched by resolved SemanticDB symbol, never by spelling, so
  * renamed imports are caught and foreign seam reads stay legal by resolution.
  */
class NoStdlibOptionEither(config: NoStdlibOptionEitherConfig)
extends SemanticRule("NoStdlibOptionEither") {

  def this() = this(NoStdlibOptionEitherConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoStdlibOptionEither")(this.config)
      .andThen(NoStdlibOptionEitherOps.validate)
      .map(newConfig => new NoStdlibOptionEither(newConfig))

  override def fix(implicit doc: SemanticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.inputPath(doc.input)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoStdlibOptionEitherOps.collect(doc, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoStdlibOptionEitherOps {

  /** Banned as exact type symbols. Members of these types (map/getOrElse/...) are deliberately
    * not banned: consuming a value a foreign API already typed as Option is legal seam usage;
    * the ban prevents spelling the containers into existence.
    */
  private val bannedTypeSymbols: Set[String] = Set(
    "scala/Option#",
    "scala/Some#",
    "scala/util/Either#",
    "scala/util/Left#",
    "scala/util/Right#",
    "scala/package.Either#"
  )

  /** Banned by prefix: the companion objects and their members (apply/when/unless/empty/cond,
    * unapply extractors) plus the None object. Scala 3 resolves Either/Left/Right occurrences
    * through the scala-package aliases, so both spellings are banned.
    */
  private val bannedTermPrefixes: List[String] = List(
    "scala/Option.",
    "scala/Some.",
    "scala/None",
    "scala/util/Either.",
    "scala/util/Left.",
    "scala/util/Right.",
    "scala/package.Either.",
    "scala/package.Left",
    "scala/package.Right"
  )

  /** The conversion methods enumerated by the ruling: entering the containers through a
    * conversion on one of the banned types.
    */
  private val bannedConversions: List[String] = List(
    "scala/Option#toOption().",
    "scala/Option#toRight().",
    "scala/Option#toLeft().",
    "scala/util/Either#toOption()."
  )

  private val generatorOwnedPrefix = "facadecontract/generator/"

  def validate(config: NoStdlibOptionEitherConfig): Configured[NoStdlibOptionEitherConfig] =
    RepoLintRuleSupport
      .severityFromString("NoStdlibOptionEither", config.severity)
      .map(_ => config)

  def isBannedSymbol(symbol: String): Boolean =
    bannedTypeSymbols.contains(symbol) ||
      bannedTermPrefixes.exists(symbol.startsWith) ||
      bannedConversions.exists(symbol.startsWith)

  def collect(implicit doc: SemanticDocument, config: NoStdlibOptionEitherConfig): List[Diagnostic] = {
    val severity   = RepoLintRuleSupport.severityUnsafe(config.severity)
    val byPosition = scala.collection.mutable.LinkedHashMap.empty[(Int, Int), (Tree, String)]

    def record(tree: Tree): Unit = {
      val sym = tree.symbol
      if (!sym.isNone) {
        val key     = (tree.pos.start, tree.pos.end)
        val current = byPosition.get(key)
        if (current.isEmpty || current.exists(_._2.length < sym.value.length)) {
          byPosition.update(key, (tree, sym.value))
        }
      }
    }

    doc.tree.collect {
      case t: Term.Name => record(t)
      case t: Type.Name => record(t)
    }

    byPosition.values.toList.collect {
      case (tree, symbol) if isBannedSymbol(symbol) && !isExempt(tree) =>
        Diagnostic(
          id = "",
          message = s"banned stdlib Option/Either symbol: $symbol " +
            "(use Maybe/Result/Abort vocabulary; generator AGENTS.md 'Kyo value and failure vocabulary')",
          position = tree.pos,
          severity = severity
        )
    }
  }

  /** Ruling #1936-1 C2(a): a banned occurrence that is a direct argument of an application whose
    * callee resolves outside the generator's own packages (generated-facade optional parameters).
    */
  private def isDirectForeignArgument(tree: Tree)(implicit doc: SemanticDocument): Boolean =
    directArgumentApply(tree).exists { apply =>
      val callee = calleeSymbol(apply)
      !callee.isNone && !callee.value.startsWith(generatorOwnedPrefix)
    }

  private def calleeSymbol(apply: Term.Apply)(implicit doc: SemanticDocument): Symbol = {
    val funSymbol = apply.fun.symbol
    if (!funSymbol.isNone) funSymbol
    else apply.fun.collect { case t: Term.Name => t }.lastOption.map(_.symbol).getOrElse(Symbol.None)
  }

  private def directArgumentApply(tree: Tree): Option[Term.Apply] =
    tree.parent match {
      case Some(assign: Term.Assign) if assign.rhs.eq(tree) =>
        argumentClauseParent(assign)
      case Some(clause: Term.ArgClause) if clause.values.exists(_.eq(tree)) =>
        clause.parent.collect { case apply: Term.Apply => apply }
      case _ =>
        None
    }

  private def argumentClauseParent(assign: Term.Assign): Option[Term.Apply] =
    assign.parent match {
      case Some(clause: Term.ArgClause) if clause.values.exists(_.eq(assign)) =>
        clause.parent.collect { case apply: Term.Apply => apply }
      case _ =>
        None
    }

  /** Ruling #1936-1 C2(b): a banned type that spells a foreign override signature. Only
    * signature positions (parameter and return types of an `override def`) qualify; banned
    * occurrences inside the body are never exempt.
    */
  private def spellsForeignOverrideSignature(tree: Tree): Boolean =
    withinOverrideSignature(tree)

  @tailrec
  private def withinOverrideSignature(tree: Tree): Boolean =
    tree.parent match {
      case None =>
        false
      case Some(defn: Defn.Def) =>
        defn.mods.exists(_.is[Mod.Override])
      case Some(_: Defn) | Some(_: Term) =>
        false
      case Some(parent) =>
        withinOverrideSignature(parent)
    }

  private def isExempt(tree: Tree)(implicit doc: SemanticDocument): Boolean =
    isDirectForeignArgument(tree) || spellsForeignOverrideSignature(tree)
}
