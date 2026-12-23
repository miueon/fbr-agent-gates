package fbrgates.cli

class ReleaseManifestSuite extends munit.FunSuite:

  private val fixture = ReleaseManifest(
    gateVersion = "0.1.0",
    mainJarSha256 = "1" * 64,
    nativeSha256ByPlatform = Map("linux-x86_64" -> ("3" * 64), "darwin-arm64" -> ("4" * 64)),
    corpusHash = "2" * 64,
    embeddedEngineHashes = Map("ast-grep" -> ("5" * 64))
  )

  test("digest matches the pinned canonical vector"):
    assertEquals(
      ReleaseManifest.digest(fixture),
      "e6fa3422dee4895034d0369747419f885d4d504dc2814accf6cbe6e10ee06497"
    )

  test("map insertion order does not change the digest"):
    val reordered = fixture.copy(
      nativeSha256ByPlatform = Map("darwin-arm64" -> ("4" * 64), "linux-x86_64" -> ("3" * 64))
    )
    assertEquals(ReleaseManifest.digest(reordered), ReleaseManifest.digest(fixture))

  test("changing any bound field changes the digest"):
    val changedCorpus = fixture.copy(corpusHash = "2" * 63 + "9")
    val changedNative = fixture.copy(
      nativeSha256ByPlatform = fixture.nativeSha256ByPlatform.updated("linux-x86_64", "9" * 64)
    )
    val changedEngine = fixture.copy(embeddedEngineHashes = Map("ast-grep" -> ("9" * 64)))
    assert(ReleaseManifest.digest(changedCorpus) != ReleaseManifest.digest(fixture))
    assert(ReleaseManifest.digest(changedNative) != ReleaseManifest.digest(fixture))
    assert(ReleaseManifest.digest(changedEngine) != ReleaseManifest.digest(fixture))

  test("rendered manifest round-trips through parse and digest verification"):
    val rendered = ReleaseManifest.render(fixture)
    ReleaseManifest.parse(rendered) match
      case ReleaseManifest.ParsedManifest.Parsed(parsed, recordedDigest) =>
        assertEquals(parsed, fixture)
        assertEquals(recordedDigest, ReleaseManifest.digest(fixture))
        assert(ReleaseManifest.verifyDigest(parsed, recordedDigest))
      case ReleaseManifest.ParsedManifest.Malformed(reason) =>
        fail(s"rendered manifest must parse: $reason")

  test("tampered manifest fields fail digest verification after parsing"):
    val rendered = ReleaseManifest.render(fixture)
    val tampered = rendered.replace("corpusHash=" + "2" * 64, "corpusHash=" + "9" * 64)
    ReleaseManifest.parse(tampered) match
      case ReleaseManifest.ParsedManifest.Parsed(parsed, recordedDigest) =>
        assert(!ReleaseManifest.verifyDigest(parsed, recordedDigest))
      case ReleaseManifest.ParsedManifest.Malformed(reason) =>
        fail(s"tampered values still parse: $reason")

  test("manifest without a digest line or with unknown fields is malformed"):
    ReleaseManifest.parse(ReleaseManifest.canonicalSerialization(fixture)) match
      case ReleaseManifest.ParsedManifest.Malformed(_) => ()
      case other                                       => fail(s"expected Malformed without digest line, got $other")
    val unknown = ReleaseManifest.render(fixture).replace("digest=", "bogus=last\ndigest=")
    ReleaseManifest.parse(unknown) match
      case ReleaseManifest.ParsedManifest.Malformed(_) => ()
      case other                                       => fail(s"expected Malformed for unknown field, got $other")
end ReleaseManifestSuite
