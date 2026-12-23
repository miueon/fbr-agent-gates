package fbrgates.cli
import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable.ListBuffer

final case class ChangedSelection(repoRoot: Path, files: List[String])

object ChangedFileSelector:

  val changedOption: String = "--changed"

  val emptySelectionMessage: String =
    "fbr-gates: no applicable .java files changed relative to HEAD"

  private val valueTakingOptions: Set[String] = Set("--format", "--rules", "--rule", "--module")

  private val showToplevelArgs: List[String] = List("rev-parse", "--show-toplevel")
  private val diffWorktreeArgs: List[String] =
    List("diff", "--name-only", "--diff-filter=ACMR", "-z", "HEAD")
  private val diffCachedArgs: List[String] =
    List("diff", "--cached", "--name-only", "--diff-filter=ACMR", "-z", "HEAD")
  private val untrackedArgs: List[String] =
    List("ls-files", "--others", "--exclude-standard", "-z")

  def emptyOutcome: CliOutcome =
    CliOutcome(ExitCodes.Clean, Nil, List(emptySelectionMessage))

  def conflictOutcome: CliOutcome =
    CliArgs.usageOutcome("cannot combine --changed with explicit file paths")

  def containsChangedOption(args: List[String]): Boolean =
    args.takeWhile(_ != "--").contains(changedOption)

  def withoutChangedOption(args: List[String]): List[String] =
    val (beforeSeparator, afterSeparator) = args.span(_ != "--")
    beforeSeparator.filterNot(_ == changedOption) ++ afterSeparator
  def explicitFileArguments(args: List[String]): List[String] =
    val files        = ListBuffer.empty[String]
    var index        = 0
    var endOfOptions = false
    while index < args.size do
      val token = args(index)
      if endOfOptions then files += token
      else if token == "--" then endOfOptions = true
      else if valueTakingOptions.contains(token) then index += 1
      else if !token.startsWith("-") then files += token
      index += 1
    files.toList

  def select(startDir: Path)(using Frame): Result[CliOutcome, ChangedSelection] < (Async & Sync) =
    runGit(startDir, showToplevelArgs).flatMap { toplevel =>
      toplevel match
        case Result.Failure(outcome) => Sync.defer(Result.fail(outcome))
        case Result.Success(stdout) =>
          Maybe.fromOption(decode(stdout).linesIterator.find(_.nonEmpty)) match
            case Present(line) => collectChanged(Path.of(line.trim).normalize())
            case Absent =>
              Sync.defer(
                Result.fail(
                  unavailableOutcome(
                    s"fbr-gates: --changed selection failed: git ${showToplevelArgs.mkString(" ")} in $startDir produced no output; engine unavailable"
                  )
                )
              )
    }
  private def collectChanged(repoRoot: Path)(using Frame): Result[CliOutcome, ChangedSelection] < (Async & Sync) =
    gitPaths(repoRoot, diffWorktreeArgs).flatMap { worktree =>
      worktree match
        case Result.Failure(outcome) => Sync.defer(Result.fail(outcome))
        case Result.Success(worktreeFiles) =>
          gitPaths(repoRoot, diffCachedArgs).flatMap { cached =>
            cached match
              case Result.Failure(outcome) => Sync.defer(Result.fail(outcome))
              case Result.Success(cachedFiles) =>
                gitPaths(repoRoot, untrackedArgs).map {
                  case Result.Failure(outcome) => Result.fail(outcome)
                  case Result.Success(untrackedFiles) =>
                    Result.succeed(
                      ChangedSelection(
                        repoRoot,
                        applicableFiles(repoRoot, worktreeFiles ++ cachedFiles ++ untrackedFiles)
                      )
                    )
                }
          }
    }

  private def applicableFiles(repoRoot: Path, listed: List[String]): List[String] =
    listed.distinct.sorted.filter { relative =>
      relative.endsWith(".java") && Files.isRegularFile(repoRoot.resolve(relative).normalize())
    }

  private def gitPaths(dir: Path, args: List[String])(using Frame): Result[CliOutcome, List[String]] < (Async & Sync) =
    runGit(dir, args).map {
      case Result.Failure(outcome) => Result.fail(outcome)
      case Result.Success(stdout)  => Result.succeed(splitNul(stdout))
    }

  private def runGit(dir: Path, args: List[String])(using Frame): Result[CliOutcome, Array[Byte]] < (Async & Sync) =
    Abort.run[CommandException](collectGitOutput(dir, args)).map {
      case Result.Success(outcome) => outcome
      case Result.Failure(error) =>
        Result.fail(
          unavailableOutcome(
            s"fbr-gates: --changed selection could not start git ${args.mkString(" ")} in $dir: ${error.getMessage}; engine unavailable"
          )
        )
      case Result.Panic(error) => throw error
    }
  private def unavailableOutcome(diagnostic: String): CliOutcome =
    CliOutcome(ExitCodes.EngineUnavailable, Nil, List(diagnostic))

  private def collectGitOutput(dir: Path, args: List[String])(using
      Frame
  ): Result[CliOutcome, Array[Byte]] < (Async & Abort[CommandException]) =
    val command = Command(("git" +: args)*).cwd(kyo.Path(dir.toString))
    Scope.run {
      for
        proc     <- command.spawn
        outFiber <- Fiber.init(Scope.run(proc.stdout.run))
        errFiber <- Fiber.init(Scope.run(proc.stderr.run))
        code     <- proc.waitFor
        outBytes <- outFiber.get
        errBytes <- errFiber.get
      yield code.toInt match
        case 0 => Result.succeed(outBytes.toArray)
        case _ =>
          val detail =
            decode(errBytes.toArray).linesIterator.find(_.nonEmpty).getOrElse("no stderr output")
          Result.fail(
            unavailableOutcome(
              s"fbr-gates: --changed selection failed: git ${args.mkString(" ")} in $dir exited ${code.toInt}: $detail; engine unavailable"
            )
          )
    }
  end collectGitOutput

  private def decode(bytes: Array[Byte]): String =
    new String(bytes, StandardCharsets.UTF_8)

  private def splitNul(bytes: Array[Byte]): List[String] =
    val paths = ListBuffer.empty[String]
    var start = 0
    var index = 0
    while index < bytes.length do
      if bytes(index) == 0.toByte then
        if index > start then paths += decode(bytes.slice(start, index))
        start = index + 1
      index += 1
    if bytes.length > start then paths += decode(bytes.slice(start, bytes.length))
    paths.toList
end ChangedFileSelector
