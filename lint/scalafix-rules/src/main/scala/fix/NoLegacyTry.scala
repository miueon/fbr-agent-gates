package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1._

final case class NoLegacyTryConfig(
  severity: String,
  excludePaths: List[String]
)

object NoLegacyTryConfig {
  val default: NoLegacyTryConfig =
    NoLegacyTryConfig(
      severity = "error",
      excludePaths = List(
        "glob:**/src_managed/**"
      )
    )

  implicit val surface: Surface[NoLegacyTryConfig] =
    metaconfig.generic.deriveSurface[NoLegacyTryConfig]

  implicit val decoder: ConfDecoder[NoLegacyTryConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoLegacyTry(config: NoLegacyTryConfig)
extends SemanticRule("NoLegacyTry") {

  def this() = this(NoLegacyTryConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoLegacyTry")(this.config)
      .andThen(NoLegacyTryOps.validate)
      .map(newConfig => new NoLegacyTry(newConfig))

  override def fix(implicit doc: SemanticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.inputPath(doc.input)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoLegacyTryOps.collect(doc, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoLegacyTryOps {

  private val bannedTypeSymbols: Set[String] = Set(
    "scala/util/Try#",
    "scala/util/Success#",
    "scala/util/Failure#"
  )

  private val bannedTermPrefixes: List[String] = List(
    "scala/util/Try.",
    "scala/util/Success.",
    "scala/util/Failure."
  )

  def validate(config: NoLegacyTryConfig): Configured[NoLegacyTryConfig] =
    RepoLintRuleSupport
      .severityFromString("NoLegacyTry", config.severity)
      .map(_ => config)

  def isBannedSymbol(symbol: String): Boolean =
    bannedTypeSymbols.contains(symbol) ||
      bannedTermPrefixes.exists(symbol.startsWith)

  def collect(implicit doc: SemanticDocument, config: NoLegacyTryConfig): List[Diagnostic] = {
    val severity   = RepoLintRuleSupport.severityUnsafe(config.severity)
    val byPosition = scala.collection.mutable.LinkedHashMap.empty[(Int, Int), (Tree, String)]

    def record(tree: Tree): Unit = {
      val sym = tree.symbol
      if (!sym.isNone) {
        val key     = (tree.pos.start, tree.pos.end)
        val current = byPosition.get(key)
        if (current.isEmpty || current.exists(entry => entry._2.length < sym.value.length)) {
          byPosition.update(key, (tree, sym.value))
        }
      }
    }

    doc.tree.collect {
      case t: Term.Name => record(t)
      case t: Type.Name => record(t)
    }

    byPosition.values.toList.collect {
      case (tree, symbol) if isBannedSymbol(symbol) =>
        Diagnostic(
          id = "NoLegacyTry",
          message = s"banned scala.util.Try carrier symbol: $symbol (use Kyo Result/Abort; convert a foreign Try at the narrow boundary)",
          position = tree.pos,
          severity = severity
        )
    }
  }
}
