package fbrgates.cli
import kyo.{Absent, Maybe, Present}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class EngineExtractionSuite extends munit.FunSuite:

  test("cache root honors FBR_GATES_HOME and defaults under the user home cache"):
    assertEquals(EmbeddedEngine.cacheRoot(Present("/tmp/gates-home"), "/home/user"), kyo.Path("/tmp/gates-home"))
    assertEquals(
      EmbeddedEngine.cacheRoot(Absent, "/home/user"),
      kyo.Path("/home/user/.cache/fbr-gates")
    )
    assertEquals(
      EmbeddedEngine.cacheRoot(Present("  "), "/home/user"),
      kyo.Path("/home/user/.cache/fbr-gates")
    )

  test("stale corpus paths are exactly the existing files outside the keep set"):
    assertEquals(
      EmbeddedEngine.staleCorpusPaths(
        List("sgconfig.yml", "sg_rules/shape-forbid-kakfa-package-typo.sg.yaml", "sg_rules/keep.sg.yaml"),
        Set("sgconfig.yml", "sg_rules/keep.sg.yaml")
      ),
      List("sg_rules/shape-forbid-kakfa-package-typo.sg.yaml")
    )
    assertEquals(EmbeddedEngine.staleCorpusPaths(Nil, Set("sgconfig.yml")), Nil)

  test("checksum manifest parsing keeps platform mappings and ignores comments"):
    val parsed = EmbeddedEngine.parseChecksums("# comment\nlinux-x64-gnu=abc123\n\nnot-an-entry\ndarwin-arm64=def456\n")
    assertEquals(parsed, Map("linux-x64-gnu" -> "abc123", "darwin-arm64" -> "def456"))

  test("checksum manifest keeps the release native-jar keys beside the binary keys"):
    val parsed = EmbeddedEngine.parseChecksums(
      "linux-x64-gnu=bin123\nnative-jar:linux-x64-gnu=jar456\nnative-jar:darwin-arm64=jar789\n"
    )
    assertEquals(Maybe.fromOption(parsed.get("linux-x64-gnu")), Present("bin123"))
    assertEquals(Maybe.fromOption(parsed.get("native-jar:linux-x64-gnu")), Present("jar456"))
    assertEquals(Maybe.fromOption(parsed.get("native-jar:darwin-arm64")), Present("jar789"))

  test("engine binary name is ast-grep everywhere except windows"):
    assertEquals(EmbeddedEngine.engineBinaryName("linux-x64-gnu"), "ast-grep")
    assertEquals(EmbeddedEngine.engineBinaryName("darwin-arm64"), "ast-grep")
    assertEquals(EmbeddedEngine.engineBinaryName("windows-x64"), "ast-grep.exe")

  test("repository root discovery walks up to the nearest .git ancestor"):
    val root = Files.createTempDirectory("fbr-gates-repo")
    try
      Files.createDirectory(root.resolve(".git"))
      val nested = root.resolve("backend/service/src")
      Files.createDirectories(nested)
      assertEquals(RepoDiscovery.findRepoRoot(nested), root)
      assertEquals(
        RepoDiscovery.childPathArg(root.resolve("backend/X.java"), root),
        "backend/X.java"
      )
      assertEquals(RepoDiscovery.childPathArg(root, root), ".")
    finally deleteRecursively(root)

  test("repository root discovery falls back to the start directory without .git"):
    val root = Files.createTempDirectory("fbr-gates-norepo")
    try
      val nested = root.resolve("a/b")
      Files.createDirectories(nested)
      assertEquals(RepoDiscovery.findRepoRoot(nested), nested)
    finally deleteRecursively(root)

  test("embedded asset availability is false for an unknown platform without panicking"):
    assertEquals(EmbeddedEngine.embeddedAssetAvailable("nonexistent-platform"), false)

  private def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists(_))
      finally stream.close()
end EngineExtractionSuite
