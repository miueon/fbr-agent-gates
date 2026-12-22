package fbrgates.cli

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

class EngineExtractionSuite extends munit.FunSuite:

  test("cache root honors FBR_GATES_HOME and defaults under the user home cache"):
    assertEquals(EmbeddedEngine.cacheRoot(Some("/tmp/gates-home"), "/home/user"), Paths.get("/tmp/gates-home"))
    assertEquals(
      EmbeddedEngine.cacheRoot(None, "/home/user"),
      Paths.get("/home/user/.cache/fbr-gates"),
    )
    assertEquals(
      EmbeddedEngine.cacheRoot(Some("  "), "/home/user"),
      Paths.get("/home/user/.cache/fbr-gates"),
    )

  test("checksum manifest parsing keeps platform mappings and ignores comments"):
    val parsed = EmbeddedEngine.parseChecksums("# comment\nlinux-x64-gnu=abc123\n\nnot-an-entry\ndarwin-arm64=def456\n")
    assertEquals(parsed, Map("linux-x64-gnu" -> "abc123", "darwin-arm64" -> "def456"))

  test("checksum manifest keeps the release native-jar keys beside the binary keys"):
    val parsed = EmbeddedEngine.parseChecksums(
      "linux-x64-gnu=bin123\nnative-jar:linux-x64-gnu=jar456\nnative-jar:darwin-arm64=jar789\n",
    )
    assertEquals(parsed.get("linux-x64-gnu"), Some("bin123"))
    assertEquals(parsed.get("native-jar:linux-x64-gnu"), Some("jar456"))
    assertEquals(parsed.get("native-jar:darwin-arm64"), Some("jar789"))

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
        "backend/X.java",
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

  private def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists(_))
      finally stream.close()

