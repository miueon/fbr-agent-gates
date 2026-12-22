package fbrgates.cli

class ReleaseManifestSuite extends munit.FunSuite:

  private val fixture = ReleaseManifest(
    gateVersion = "0.1.0",
    mainJarSha256 = "1" * 64,
    nativeSha256ByPlatform = Map("linux-x86_64" -> ("3" * 64), "darwin-arm64" -> ("4" * 64)),
    corpusHash = "2" * 64,
    embeddedEngineHashes = Map("ast-grep" -> ("5" * 64)),
  )

  test("digest matches the pinned canonical vector"):
    assertEquals(
      ReleaseManifest.digest(fixture),
      "e6fa3422dee4895034d0369747419f885d4d504dc2814accf6cbe6e10ee06497",
    )

  test("map insertion order does not change the digest"):
    val reordered = fixture.copy(
      nativeSha256ByPlatform = Map("darwin-arm64" -> ("4" * 64), "linux-x86_64" -> ("3" * 64)),
    )
    assertEquals(ReleaseManifest.digest(reordered), ReleaseManifest.digest(fixture))

  test("changing any bound field changes the digest"):
    val changedCorpus = fixture.copy(corpusHash = "2" * 63 + "9")
    val changedNative = fixture.copy(
      nativeSha256ByPlatform = fixture.nativeSha256ByPlatform.updated("linux-x86_64", "9" * 64),
    )
    val changedEngine = fixture.copy(embeddedEngineHashes = Map("ast-grep" -> ("9" * 64)))
    assert(ReleaseManifest.digest(changedCorpus) != ReleaseManifest.digest(fixture))
    assert(ReleaseManifest.digest(changedNative) != ReleaseManifest.digest(fixture))
    assert(ReleaseManifest.digest(changedEngine) != ReleaseManifest.digest(fixture))
