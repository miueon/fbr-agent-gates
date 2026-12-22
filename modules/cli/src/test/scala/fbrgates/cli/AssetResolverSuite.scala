package fbrgates.cli

import java.nio.file.Paths

class AssetResolverSuite extends munit.FunSuite:

  private val manifest = ReleaseManifest(
    gateVersion = "0.1.0",
    mainJarSha256 = "1" * 64,
    nativeSha256ByPlatform = Map("linux-x86_64" -> ("3" * 64)),
    corpusHash = "2" * 64,
    embeddedEngineHashes = Map.empty,
  )

  test("selection fails closed until issue 014 and preserves the last good selection"):
    val lastGood = AssetSelection.Selected("digest-last-good", Paths.get("native.jar"))
    val selection = AssetResolver.select(
      manifest,
      platform = "linux-x86_64",
      nativeArchive = Some(Paths.get("native.jar")),
      lastGood = Some(lastGood),
    )
    selection match
      case AssetSelection.Unavailable(reason) =>
        assert(reason.contains("issue 014"))
        assert(reason.contains("digest-last-good"))
      case AssetSelection.Selected(_, _) =>
        fail("stub resolver must fail closed in this build")
    assertEquals(AssetResolver.exitCodeFor(selection), ExitCodes.EngineUnavailable)

  test("only engine-backed commands need a native asset"):
    assert(AssetResolver.needsNativeAsset("shape"))
    assert(AssetResolver.needsNativeAsset("all"))
    assert(AssetResolver.needsNativeAsset("doctor"))
    assert(!AssetResolver.needsNativeAsset("version"))
    assert(!AssetResolver.needsNativeAsset("java-lint"))
    assert(!AssetResolver.needsNativeAsset("error-prone"))
    assert(!AssetResolver.needsNativeAsset("rules"))
