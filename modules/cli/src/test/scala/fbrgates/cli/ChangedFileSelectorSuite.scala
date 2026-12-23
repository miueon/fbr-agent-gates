package fbrgates.cli

import kyo.Result

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

class ChangedFileSelectorSuite extends munit.FunSuite:

  private val stagedRoots     = mutable.ListBuffer.empty[Path]
  private val stagedWorktrees = mutable.ListBuffer.empty[Path]

  override def afterAll(): Unit =
    stagedWorktrees.foreach { worktree =>
      val _ =
        Result.catching[Throwable](runGitQuiet(worktree.getParent, "worktree", "remove", "--force", worktree.toString))
    }
    stagedRoots.foreach(deleteRecursively)
    stagedWorktrees.foreach(deleteRecursively)

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try stream.iterator().asScala.toSeq.sortBy(_.toString.length).reverse.foreach(Files.deleteIfExists(_))
      finally stream.close()

  private def assumeGitAvailable(): Unit =
    val available =
      try
        val process = new ProcessBuilder("git", "--version").redirectErrorStream(true).start()
        val _       = process.getInputStream.readAllBytes()
        process.waitFor() == 0
      catch case _: Throwable => false
    assume(available, "git is required for changed-selection fixtures")

  private def runGitQuiet(dir: Path, args: String*): Int =
    val builder = new ProcessBuilder(("git" +: args.toList)*).directory(dir.toFile).redirectErrorStream(true)
    val process = builder.start()
    val _       = process.getInputStream.readAllBytes()
    process.waitFor()

  private def runGit(dir: Path, args: String*): Unit =
    val builder = new ProcessBuilder(("git" +: args.toList)*).directory(dir.toFile).redirectErrorStream(true)
    val process = builder.start()
    val output  = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    assertEquals(process.waitFor(), 0, output)
  private def writeFile(root: Path, relative: String, content: String): Path =
    val path = root.resolve(relative)
    Files.createDirectories(path.getParent)
    Files.writeString(path, content, StandardCharsets.UTF_8)
    path

  private def javaSource(className: String): String =
    s"""package com.example;
       |
       |public class $className {
       |  public static void main(String[] args) {
       |    System.out.println("$className");
       |  }
       |}
       |""".stripMargin

  private def newRepo(): Path =
    assumeGitAvailable()
    val root = Files.createTempDirectory("fbr-gates-changed-").normalize()
    stagedRoots += root
    runGit(root, "init", "-q")
    runGit(root, "config", "user.email", "changed@test.local")
    runGit(root, "config", "user.name", "Changed Selection Test")
    runGit(root, "config", "commit.gpgsign", "false")
    writeFile(root, ".gitignore", "build/\n")
    writeFile(root, "src/main/java/com/example/Base.java", javaSource("Base"))
    writeFile(root, "src/test/java/com/example/BaseTest.java", javaSource("BaseTest"))
    writeFile(root, "src/main/java/com/example/Removed.java", javaSource("Removed"))
    writeFile(root, "README.md", "# fixture\n")
    runGit(root, "add", "-A")
    runGit(root, "commit", "-qm", "baseline")
    root

  private def selected(result: Result[CliOutcome, ChangedSelection]): ChangedSelection = result match
    case Result.Success(selection) => selection
    case Result.Failure(outcome) =>
      fail(s"expected a selection, got exit ${outcome.exitCode}: ${outcome.stderr}")
    case Result.Panic(error) => throw error

  private def selectFiles(startDir: Path): List[String] =
    selected(TestRuntime.runAsync(ChangedFileSelector.select(startDir))).files
  test(
    "selection includes staged, unstaged and untracked .java files, deduplicated and sorted, excluding deleted, ignored and unsupported paths"
  ):
    val root = newRepo()
    writeFile(root, "src/main/java/com/example/Base.java", javaSource("Base") + "// touched\n")
    writeFile(root, "src/test/java/com/example/BaseTest.java", javaSource("BaseTest") + "// staged\n")
    runGit(root, "add", "src/test/java/com/example/BaseTest.java")
    writeFile(root, "src/test/java/com/example/BaseTest.java", javaSource("BaseTest") + "// unstaged too\n")
    writeFile(root, "src/main/java/com/example/New File.java", javaSource("NewFile"))
    writeFile(root, "src/test/java/com/example/NewTest.java", javaSource("NewTest"))
    Files.delete(root.resolve("src/main/java/com/example/Removed.java"))
    writeFile(root, "build/Ignored.java", javaSource("Ignored"))
    writeFile(root, "notes.txt", "notes\n")
    writeFile(root, "README.md", "# fixture\nchanged\n")

    val selection = selected(TestRuntime.runAsync(ChangedFileSelector.select(root)))
    assertEquals(selection.repoRoot, root)
    assertEquals(
      selection.files.toSet,
      Set(
        "src/main/java/com/example/Base.java",
        "src/main/java/com/example/New File.java",
        "src/test/java/com/example/BaseTest.java",
        "src/test/java/com/example/NewTest.java"
      )
    )
    assertEquals(selection.files.distinct, selection.files, "selection must be deduplicated")
    assertEquals(selection.files, selection.files.sorted, "selection must be sorted")

  test("a staged rename selects the destination path and not the source"):
    val root = newRepo()
    runGit(root, "mv", "src/main/java/com/example/Base.java", "src/main/java/com/example/Renamed.java")
    val files = selectFiles(root)
    assert(files.contains("src/main/java/com/example/Renamed.java"), files)
    assert(!files.contains("src/main/java/com/example/Base.java"), files)

  test("a clean repository selects no files and the empty outcome is a clean stderr-only notice"):
    val root      = newRepo()
    val selection = selected(TestRuntime.runAsync(ChangedFileSelector.select(root)))
    assertEquals(selection.files, Nil)
    assertEquals(ChangedFileSelector.emptyOutcome.exitCode, ExitCodes.Clean)
    assertEquals(ChangedFileSelector.emptyOutcome.stdout, Nil)
    assertEquals(ChangedFileSelector.emptyOutcome.stderr, List(ChangedFileSelector.emptySelectionMessage))

  test("a non-Git directory fails selection closed with exit 3"):
    assumeGitAvailable()
    val dir = Files.createTempDirectory("fbr-gates-notrepo-").normalize()
    stagedRoots += dir
    TestRuntime.runAsync(ChangedFileSelector.select(dir)) match
      case Result.Failure(outcome) =>
        assertEquals(outcome.exitCode, ExitCodes.EngineUnavailable)
        assertEquals(outcome.stdout, Nil)
        assert(outcome.stderr.head.contains("git"), outcome.stderr)
      case Result.Success(selection) => fail(s"expected selection failure, got $selection")
      case Result.Panic(error)       => throw error
  test("selection from a subdirectory matches selection from the repository root"):
    val root = newRepo()
    writeFile(root, "src/main/java/com/example/New File.java", javaSource("NewFile"))
    val fromRoot   = selected(TestRuntime.runAsync(ChangedFileSelector.select(root)))
    val fromSubdir = selected(TestRuntime.runAsync(ChangedFileSelector.select(root.resolve("src/main"))))
    assertEquals(fromSubdir.repoRoot, fromRoot.repoRoot)
    assertEquals(fromSubdir.files, fromRoot.files)

  test("selection from a linked worktree resolves that worktree as the repository root"):
    val root     = newRepo()
    val worktree = Files.createTempDirectory("fbr-gates-worktree-").normalize()
    stagedWorktrees += worktree
    runGit(root, "worktree", "add", "--detach", worktree.toString)
    writeFile(worktree, "src/main/java/com/example/Base.java", javaSource("Base") + "// worktree\n")
    writeFile(worktree, "src/test/java/com/example/WtTest.java", javaSource("WtTest"))
    val selection = selected(TestRuntime.runAsync(ChangedFileSelector.select(worktree)))
    assertEquals(selection.repoRoot, worktree)
    assertEquals(
      selection.files.toSet,
      Set("src/main/java/com/example/Base.java", "src/test/java/com/example/WtTest.java")
    )

  test(
    "forked java-lint --changed equals the explicit invocation from the repository root, including --module forwarding"
  ):
    val root = newRepo()
    writeFile(root, "src/main/java/com/example/Base.java", javaSource("Base") + "// unstaged\n")
    writeFile(root, "src/test/java/com/example/BaseTest.java", javaSource("BaseTest") + "// staged\n")
    runGit(root, "add", "src/test/java/com/example/BaseTest.java")
    writeFile(root, "src/main/java/com/example/New File.java", javaSource("NewFile"))
    writeFile(root, "src/test/java/com/example/NewTest.java", javaSource("NewTest"))
    val selection = selected(TestRuntime.runAsync(ChangedFileSelector.select(root)))
    assertEquals(
      selection.files.toSet,
      Set(
        "src/main/java/com/example/Base.java",
        "src/main/java/com/example/New File.java",
        "src/test/java/com/example/BaseTest.java",
        "src/test/java/com/example/NewTest.java"
      )
    )
    val viaChanged  = forkMain(root, List("java-lint", "--changed", "--rules", "NO_SYSTEM_OUT"))
    val viaExplicit = forkMain(root, List("java-lint", "--rules", "NO_SYSTEM_OUT") ++ selection.files)
    assertEquals(viaChanged.exitCode, ExitCodes.FindingsAtError, viaChanged.stderr)
    assertEquals(viaChanged.stdout.linesIterator.count(_.contains("NO_SYSTEM_OUT")), 4)
    assertEquals(
      (viaChanged.exitCode, viaChanged.stdout, viaChanged.stderr),
      (viaExplicit.exitCode, viaExplicit.stdout, viaExplicit.stderr)
    )
    val changedWithModule =
      forkMain(root, List("java-lint", "--changed", "--module", ":backend:service", "--rules", "NO_SYSTEM_OUT"))
    val explicitWithModule =
      forkMain(root, List("java-lint", "--module", ":backend:service", "--rules", "NO_SYSTEM_OUT") ++ selection.files)
    assertEquals(
      (changedWithModule.exitCode, changedWithModule.stdout, changedWithModule.stderr),
      (explicitWithModule.exitCode, explicitWithModule.stdout, explicitWithModule.stderr)
    )

  test("forked java-lint --changed from a subdirectory equals the root explicit invocation"):
    val root = newRepo()
    writeFile(root, "src/main/java/com/example/New File.java", javaSource("NewFile"))
    writeFile(root, "src/test/java/com/example/NewTest.java", javaSource("NewTest"))
    runGit(root, "add", "src/test/java/com/example/NewTest.java")
    val selection   = selected(TestRuntime.runAsync(ChangedFileSelector.select(root)))
    val viaExplicit = forkMain(root, List("java-lint", "--rules", "NO_SYSTEM_OUT") ++ selection.files)
    val viaSubdir   = forkMain(root.resolve("src/main"), List("java-lint", "--changed", "--rules", "NO_SYSTEM_OUT"))
    assertEquals(viaExplicit.stdout.linesIterator.count(_.contains("NO_SYSTEM_OUT")), 2)
    assertEquals(
      (viaSubdir.exitCode, viaSubdir.stdout, viaSubdir.stderr),
      (viaExplicit.exitCode, viaExplicit.stdout, viaExplicit.stderr)
    )
  test("all and shape parse --changed alone and reject it with explicit paths as a usage error"):
    AllCommand.parseArgs(List("--changed")) match
      case Result.Success(args) =>
        assert(args.changed)
        assertEquals(args.files, Nil)
      case Result.Failure(outcome) => fail(s"expected --changed to parse for all: ${outcome.stderr}")
      case Result.Panic(error)     => throw error
    AllCommand.parseArgs(List("--changed", "A.java")) match
      case Result.Failure(outcome) =>
        assertEquals(outcome.exitCode, ExitCodes.Usage)
        assert(outcome.stderr.head.contains("cannot combine --changed with explicit file paths"))
      case Result.Success(_)   => fail("expected all --changed conflict to fail")
      case Result.Panic(error) => throw error
    ShapeCommand.parseArgs(List("--changed")) match
      case Result.Success(args)    => assert(args.changed)
      case Result.Failure(outcome) => fail(s"expected --changed to parse for shape: ${outcome.stderr}")
      case Result.Panic(error)     => throw error
    ShapeCommand.parseArgs(List("--changed", "A.java")) match
      case Result.Failure(outcome) =>
        assertEquals(outcome.exitCode, ExitCodes.Usage)
        assert(outcome.stderr.head.contains("cannot combine --changed with explicit file paths"))
      case Result.Success(_)   => fail("expected shape --changed conflict to fail")
      case Result.Panic(error) => throw error

  test("java-lint and error-prone reject --changed with explicit paths before any selection"):
    val javaLint = TestRuntime.runAsync(JavaLintCommand.run(List("--changed", "A.java")))
    assertEquals(javaLint.exitCode, ExitCodes.Usage)
    assert(javaLint.stderr.head.contains("cannot combine --changed with explicit file paths"))
    val errorProne = TestRuntime.runAsync(ErrorProneCommand.run(List("--changed", "A.java")))
    assertEquals(errorProne.exitCode, ExitCodes.Usage)
    assert(errorProne.stderr.head.contains("cannot combine --changed with explicit file paths"))
    val javaLintEqualsForm =
      TestRuntime.runAsync(JavaLintCommand.run(List("--changed", "--module=:backend:service", "A.java")))
    assertEquals(javaLintEqualsForm.exitCode, ExitCodes.Usage)
    assert(javaLintEqualsForm.stderr.head.contains("cannot combine --changed with explicit file paths"))
    val errorProneEqualsForm =
      TestRuntime.runAsync(ErrorProneCommand.run(List("--changed", "--rules=NO_SYSTEM_OUT", "A.java")))
    assertEquals(errorProneEqualsForm.exitCode, ExitCodes.Usage)
    assert(errorProneEqualsForm.stderr.head.contains("cannot combine --changed with explicit file paths"))

  test("--help wins over --changed handling"):
    val javaLint = TestRuntime.runAsync(JavaLintCommand.run(List("--changed", "--help")))
    assertEquals(javaLint.exitCode, ExitCodes.Clean)
    assert(javaLint.stdout.mkString("\n").contains("Usage:"))
    val shape = TestRuntime.runAsync(ShapeCommand.run(List("--changed", "--help")))
    assertEquals(shape.exitCode, ExitCodes.Clean)
    assert(shape.stdout.mkString("\n").contains("--changed"))
    val all = TestRuntime.runAsync(AllCommand.run(List("--changed", "--help")))
    assertEquals(all.exitCode, ExitCodes.Clean)
    assert(all.stdout.mkString("\n").contains("--changed"))
  private final case class ForkedRun(exitCode: Int, stdout: String, stderr: String)

  private def forkMain(dir: Path, args: List[String]): ForkedRun =
    val javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      (List(javaBin, "-cp", System.getProperty("java.class.path"), "fbrgates.cli.Main") ++ args)*
    ).directory(dir.toFile).start()
    val stdout = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    val stderr = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
    ForkedRun(process.waitFor(), stdout, stderr)

  test("all --changed on an empty selection exits 0 with the notice on stderr and nothing on stdout (forked CLI)"):
    val root = newRepo()
    val run  = forkMain(root, List("all", "--changed"))
    assertEquals(run.exitCode, ExitCodes.Clean, run.stderr)
    assertEquals(run.stdout.trim, "")
    assert(run.stderr.contains(ChangedFileSelector.emptySelectionMessage), run.stderr)

  test("all --changed outside a Git repository exits 3 (forked CLI)"):
    assumeGitAvailable()
    val dir = Files.createTempDirectory("fbr-gates-notrepo-fork-").normalize()
    stagedRoots += dir
    val run = forkMain(dir, List("all", "--changed"))
    assertEquals(run.exitCode, ExitCodes.EngineUnavailable, run.stderr)
    assert(run.stderr.contains("--changed selection"), run.stderr)
end ChangedFileSelectorSuite
