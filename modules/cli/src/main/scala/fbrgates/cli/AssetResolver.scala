package fbrgates.cli

import java.nio.file.Path

enum AssetSelection derives CanEqual:
  case Selected(manifestDigest: String, nativeArchive: Path)
  case Unavailable(reason: String)

object AssetResolver:

  val nativeAssetCommands: Set[String] = Set("shape", "doctor", "all", "rules")

  def needsNativeAsset(command: String): Boolean = nativeAssetCommands.contains(command)

  def select(
      manifest: ReleaseManifest,
      platform: String,
      nativeArchive: Option[Path],
      lastGood: Option[AssetSelection],
  ): AssetSelection =
    val preserved = lastGood match
      case Some(AssetSelection.Selected(digest, _)) => s"last good selection $digest preserved"
      case Some(AssetSelection.Unavailable(_))      => "previous unavailable selection preserved"
      case None                                     => "no last good selection"
    val _ = (manifest, platform, nativeArchive)
    AssetSelection.Unavailable(
      s"fbr-gates: asset resolution is not available in this build (issue 014); $preserved; native archives are passed explicitly as data only when a command needs one",
    )

  def exitCodeFor(selection: AssetSelection): Int = selection match
    case AssetSelection.Selected(_, _) => ExitCodes.Clean
    case AssetSelection.Unavailable(_) => ExitCodes.EngineUnavailable
