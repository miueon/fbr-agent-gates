package fbrgates.cli

import java.nio.file.Paths
import kyo.Maybe

class AssetResolverSuite extends munit.FunSuite:

  test("explicit native jar wins over sibling, embedded and last-good cache"):
    val selection = AssetResolver.select(
      platform = "linux-x64-gnu",
      explicitJar = Maybe.Present(Paths.get("explicit.jar")),
      siblingJar = Maybe.Present(Paths.get("sibling.jar")),
      embeddedAvailable = true,
      lastGoodCacheVerified = true,
      manifestDigest = Maybe.Present("digest-1"),
    )
    assertEquals(selection, AssetSelection.Selected("digest-1", Paths.get("explicit.jar")))
    assertEquals(AssetResolver.exitCodeFor(selection), ExitCodes.Clean)

  test("sibling native jar wins over embedded asset and last-good cache"):
    val selection = AssetResolver.select(
      platform = "linux-x64-gnu",
      explicitJar = Maybe.Absent,
      siblingJar = Maybe.Present(Paths.get("sibling.jar")),
      embeddedAvailable = true,
      lastGoodCacheVerified = true,
      manifestDigest = Maybe.Absent,
    )
    assertEquals(selection, AssetSelection.Selected("embedded-checksums", Paths.get("sibling.jar")))

  test("embedded asset wins over the last-good cache (dev packaged jar path)"):
    val selection = AssetResolver.select(
      platform = "linux-x64-gnu",
      explicitJar = Maybe.Absent,
      siblingJar = Maybe.Absent,
      embeddedAvailable = true,
      lastGoodCacheVerified = true,
      manifestDigest = Maybe.Absent,
    )
    assertEquals(selection, AssetSelection.Embedded("linux-x64-gnu"))

  test("verified last-good cache is preserved when no archive source exists"):
    val selection = AssetResolver.select(
      platform = "linux-x64-gnu",
      explicitJar = Maybe.Absent,
      siblingJar = Maybe.Absent,
      embeddedAvailable = false,
      lastGoodCacheVerified = true,
      manifestDigest = Maybe.Absent,
    )
    assertEquals(selection, AssetSelection.LastGoodCache("linux-x64-gnu"))

  test("no source at all fails closed naming the sibling, the env override and the matrix"):
    val selection = AssetResolver.select(
      platform = "linux-x64-gnu",
      explicitJar = Maybe.Absent,
      siblingJar = Maybe.Absent,
      embeddedAvailable = false,
      lastGoodCacheVerified = false,
      manifestDigest = Maybe.Absent,
    )
    selection match
      case AssetSelection.Unavailable(reason) =>
        assert(reason.contains("fbr-gates-native-0.1.0-linux-x64-gnu.jar"))
        assert(reason.contains("FBR_GATES_NATIVE_JAR"))
        assert(reason.contains("linux-x64-gnu"))
        assert(reason.contains("windows-x64"))
      case other => fail(s"expected Unavailable, got $other")
    assertEquals(AssetResolver.exitCodeFor(selection), ExitCodes.EngineUnavailable)

  test("native jar file name carries gate version and platform"):
    assertEquals(
      AssetResolver.nativeJarFileName("0.1.0", "darwin-arm64"),
      "fbr-gates-native-0.1.0-darwin-arm64.jar",
    )

  test("native jar sha verification distinguishes match, mismatch and missing expectation"):
    val expected = Maybe.Present("a" * 64)
    assertEquals(
      AssetResolver.verifyNativeJarSha(expected, "a" * 64),
      NativeJarCheck.Verified("a" * 64),
    )
    assertEquals(
      AssetResolver.verifyNativeJarSha(expected, "b" * 64),
      NativeJarCheck.Mismatch("a" * 64, "b" * 64),
    )
    assertEquals(
      AssetResolver.verifyNativeJarSha(Maybe.Absent, "b" * 64),
      NativeJarCheck.NoExpectedChecksum("b" * 64),
    )

  test("only engine-backed commands need a native asset"):
    assert(AssetResolver.needsNativeAsset("shape"))
    assert(AssetResolver.needsNativeAsset("all"))
    assert(AssetResolver.needsNativeAsset("doctor"))
    assert(AssetResolver.needsNativeAsset("rules"))
    assert(!AssetResolver.needsNativeAsset("version"))
    assert(!AssetResolver.needsNativeAsset("java-lint"))
    assert(!AssetResolver.needsNativeAsset("error-prone"))
