package fbrgates.cli

class PlatformSuite extends munit.FunSuite:

  test("linux amd64 on glibc maps to the supported linux-x64-gnu platform"):
    assertEquals(Platform.platformId("Linux", "amd64", isMuslDetected = false), "linux-x64-gnu")
    assertEquals(Platform.platformId("Linux", "x86_64", isMuslDetected = false), "linux-x64-gnu")
    assert(Platform.isSupported("linux-x64-gnu"))

  test("musl linux maps to linux-x64-musl, is unsupported, and the diagnostic names the matrix"):
    assert(Platform.isMuslMarker("libc.musl-x86_64.so.1"))
    assert(Platform.isMuslEnvironment(Seq("musl")))
    assert(!Platform.isMuslEnvironment(Seq("glibc", "GNU libc")))
    val platform = Platform.platformId("Linux", "amd64", isMuslDetected = true)
    assertEquals(platform, "linux-x64-musl")
    assert(!Platform.isSupported(platform))
    val diagnostic = Platform.unsupportedDiagnostic(platform)
    assert(diagnostic.contains("unsupported platform linux-x64-musl"))
    assert(diagnostic.contains("musl"))
    assert(diagnostic.contains("supported matrix: linux-x64-gnu"))

  test("other platforms map deterministically and stay outside this issue's supported matrix"):
    assertEquals(Platform.platformId("Mac OS X", "aarch64", isMuslDetected = false), "darwin-arm64")
    assertEquals(Platform.platformId("Windows 11", "amd64", isMuslDetected = false), "windows-x64")
    assertEquals(Platform.supportedMatrix, List("linux-x64-gnu"))
    assert(!Platform.isSupported("darwin-arm64"))
    assert(Platform.unsupportedDiagnostic("darwin-arm64").contains("supported matrix: linux-x64-gnu"))
