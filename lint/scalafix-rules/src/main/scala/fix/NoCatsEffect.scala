package fix

import metaconfig.ConfDecoder
import metaconfig.Configured
import metaconfig.generic.Surface

import scala.meta._
import scalafix.Patch
import scalafix.lint.Diagnostic
import scalafix.v1._

final case class NoCatsEffectConfig(
  severity: String,
  excludePaths: List[String]
)

object NoCatsEffectConfig {
  val default: NoCatsEffectConfig =
    NoCatsEffectConfig(
      severity = "error",
      excludePaths = List(
        "glob:**/src_managed/**"
      )
    )

  implicit val surface: Surface[NoCatsEffectConfig] =
    metaconfig.generic.deriveSurface[NoCatsEffectConfig]

  implicit val decoder: ConfDecoder[NoCatsEffectConfig] =
    metaconfig.generic.deriveDecoder(default)
}

class NoCatsEffect(config: NoCatsEffectConfig)
extends SemanticRule("NoCatsEffect") {

  def this() = this(NoCatsEffectConfig.default)

  override def isLinter = true

  override def withConfiguration(config: Configuration): Configured[Rule] =
    config.conf
      .getOrElse("NoCatsEffect")(this.config)
      .andThen(NoCatsEffectOps.validate)
      .map(newConfig => new NoCatsEffect(newConfig))

  override def fix(implicit doc: SemanticDocument): Patch = {
    val pathOpt = RepoLintRuleSupport.inputPath(doc.input)
    if (RepoLintRuleSupport.isExcluded(pathOpt, config.excludePaths)) Patch.empty
    else NoCatsEffectOps.collect(doc, config).map(Patch.lint).asPatch
  }
}

private[fix] object NoCatsEffectOps {

  private val bannedPrefix = "cats/effect/"

  def validate(config: NoCatsEffectConfig): Configured[NoCatsEffectConfig] =
    RepoLintRuleSupport
      .severityFromString("NoCatsEffect", config.severity)
      .map(_ => config)

  def isBannedSymbol(symbol: String): Boolean =
    symbol.startsWith(bannedPrefix)

  def collect(implicit doc: SemanticDocument, config: NoCatsEffectConfig): List[Diagnostic] = {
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
          id = "NoCatsEffect",
          message = s"banned Cats Effect symbol: $symbol (owned code is Kyo-native; use Kyo effects and primitives)",
          position = tree.pos,
          severity = severity
        )
    }
  }
}
