package fbrgates.cli

import kyo.{Maybe, Path}

enum AssetSelection derives CanEqual:
  case Selected(manifestDigest: String, nativeArchive: Path)
  case Embedded(platform: String)
  case LastGoodCache(platform: String)
  case Unavailable(reason: String)

enum NativeJarCheck derives CanEqual:
  case Verified(sha256: String)
  case Mismatch(expected: String, actual: String)
  case NoExpectedChecksum(actual: String)

object AssetResolver:

  val nativeAssetEnvironmentVariable: String = "FBR_GATES_NATIVE_JAR"
  val manifestFileName: String               = "release-manifest"

  val nativeAssetCommands: Set[String] = Set("shape", "doctor", "all", "rules")

  def needsNativeAsset(command: String): Boolean = nativeAssetCommands.contains(command)

  def nativeJarFileName(gateVersion: String, platform: String): String =
    s"fbr-gates-native-$gateVersion-$platform.jar"

  def select(
      platform: String,
      explicitJar: Maybe[Path],
      siblingJar: Maybe[Path],
      embeddedAvailable: Boolean,
      lastGoodCacheVerified: Boolean,
      manifestDigest: Maybe[String]
  ): AssetSelection =
    val digest = manifestDigest match
      case Maybe.Present(value) => value
      case Maybe.Absent         => "embedded-checksums"
    explicitJar match
      case Maybe.Present(path) =>
        AssetSelection.Selected(digest, path)
      case Maybe.Absent =>
        siblingJar match
          case Maybe.Present(path) =>
            AssetSelection.Selected(digest, path)
          case Maybe.Absent =>
            if embeddedAvailable then AssetSelection.Embedded(platform)
            else if lastGoodCacheVerified then AssetSelection.LastGoodCache(platform)
            else
              AssetSelection.Unavailable(
                s"fbr-gates: native engine asset unavailable for platform $platform: $nativeAssetEnvironmentVariable is not set, " +
                  s"no sibling ${nativeJarFileName(GateVersion.version, platform)} next to the main jar, no embedded asset in this artifact, " +
                  "and no verified last-good cache; supported matrix: " +
                  s"${Platform.supportedMatrix.mkString(", ")}; engine unavailable"
              )
  end select

  def verifyNativeJarSha(expected: Maybe[String], actual: String): NativeJarCheck =
    expected match
      case Maybe.Present(expectedSha) =>
        if expectedSha == actual then NativeJarCheck.Verified(actual)
        else NativeJarCheck.Mismatch(expectedSha, actual)
      case Maybe.Absent => NativeJarCheck.NoExpectedChecksum(actual)

  def exitCodeFor(selection: AssetSelection): Int = selection match
    case AssetSelection.Selected(_, _)   => ExitCodes.Clean
    case AssetSelection.Embedded(_)      => ExitCodes.Clean
    case AssetSelection.LastGoodCache(_) => ExitCodes.Clean
    case AssetSelection.Unavailable(_)   => ExitCodes.EngineUnavailable
end AssetResolver
