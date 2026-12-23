package fbrgates.cli

class PlatformSuite extends munit.FunSuite:

  private val matrixText =
    "supported matrix: linux-x64-gnu, linux-arm64-gnu, darwin-x64, darwin-arm64, windows-x64"

  test("linux amd64 on glibc maps to the supported linux-x64-gnu platform"):
    assertEquals(Platform.platformId("Linux", "amd64", isMuslDetected = false), "linux-x64-gnu")
    assertEquals(Platform.platformId("Linux", "x86_64", isMuslDetected = false), "linux-x64-gnu")
    assert(Platform.isSupported("linux-x64-gnu"))

  test("the declared matrix covers linux arm64, darwin x64/arm64 and windows x64"):
    assertEquals(
      Platform.supportedMatrix,
      List("linux-x64-gnu", "linux-arm64-gnu", "darwin-x64", "darwin-arm64", "windows-x64")
    )
    assertEquals(Platform.platformId("Linux", "aarch64", isMuslDetected = false), "linux-arm64-gnu")
    assertEquals(Platform.platformId("Mac OS X", "x86_64", isMuslDetected = false), "darwin-x64")
    assertEquals(Platform.platformId("Mac OS X", "aarch64", isMuslDetected = false), "darwin-arm64")
    assertEquals(Platform.platformId("Windows 11", "amd64", isMuslDetected = false), "windows-x64")
    Platform.supportedMatrix.foreach(platform => assert(Platform.isSupported(platform)))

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
    assert(diagnostic.contains(matrixText))

  test("platforms outside the matrix map deterministically and stay unsupported"):
    assertEquals(Platform.platformId("FreeBSD", "amd64", isMuslDetected = false), "freebsd-x64")
    assert(!Platform.isSupported("freebsd-x64"))
    assert(Platform.unsupportedDiagnostic("freebsd-x64").contains(matrixText))
    assert(Platform.unsupportedDiagnostic("freebsd-x64").contains("unsupported platform freebsd-x64"))
end PlatformSuite
