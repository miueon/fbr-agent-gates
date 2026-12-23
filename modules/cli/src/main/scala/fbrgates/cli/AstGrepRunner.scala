package fbrgates.cli

import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable.ListBuffer

object RepoDiscovery:

  def findRepoRoot(start: Path): Path =
    val absoluteStart = start.toAbsolutePath.normalize()
    val candidates    = Iterator.iterate(absoluteStart)(_.getParent).takeWhile(_ != null)
    candidates.find(directory => Files.exists(directory.resolve(".git"))).getOrElse(absoluteStart)

  def childPathArg(absolutePath: Path, repoRoot: Path): String =
    val normalizedAbsolute = absolutePath.toAbsolutePath.normalize()
    val normalizedRoot     = repoRoot.toAbsolutePath.normalize()
    if normalizedAbsolute.startsWith(normalizedRoot) then
      val relative = normalizedRoot.relativize(normalizedAbsolute).toString.replace('\\', '/')
      if relative.isEmpty then "." else relative
    else normalizedAbsolute.toString.replace('\\', '/')

final case class AstGrepRun(findings: List[Finding], exitCode: Int, stderr: String, parseFailureCount: Int)

object AstGrepRunner:

  private val maxCapturedStderrChars: Int = 1000000

  def run(
      enginePath: kyo.Path,
      configPath: kyo.Path,
      repoRoot: kyo.Path,
      childArgs: List[String],
      witness: String
  )(using Frame): AstGrepRun < (Async & Sync) =
    val argv =
      List(enginePath.toString, "scan", "--config", configPath.toString, "--json=stream", "--color=never") ++ childArgs
    Abort.run[CommandException](collect(Command(argv*).cwd(repoRoot), witness)).map {
      case Result.Success(run) => run
      case Result.Failure(e)   => throw e
      case Result.Panic(t)     => throw t
    }

  private final case class LineFeed(buffer: Array[Byte])

  private def feedLine(feed: LineFeed, byte: Byte, onLine: String => Unit): LineFeed =
    val next = feed.buffer :+ byte
    if byte == '\n'.toByte then
      onLine(new String(next, 0, next.length - 1, StandardCharsets.UTF_8))
      LineFeed(Array.emptyByteArray)
    else LineFeed(next)

  private def onFindingLine(line: String, witness: String, findings: ListBuffer[Finding]): Int =
    if line.trim.nonEmpty then
      AstGrepFinding.parseLine(line, witness) match
        case Present(finding) =>
          findings += finding
          0
        case Absent => 1
    else 0

  private def collect(command: Command, witness: String)(using
      Frame
  ): AstGrepRun < (Async & Abort[CommandException]) =
    Scope.run {
      for
        proc <- command.spawn
        outFiber <- Fiber.init(
          Scope.run(
            proc.stdout.fold((LineFeed(Array.emptyByteArray), ListBuffer.empty[Finding], 0)) {
              case ((feed, findings, failures), byte) =>
                Sync.defer {
                  var added    = 0
                  val nextFeed = feedLine(feed, byte, line => added += onFindingLine(line, witness, findings))
                  (nextFeed, findings, failures + added)
                }
            }
          )
        )
        errFiber <- Fiber.init(
          Scope.run(
            proc.stderr.fold((LineFeed(Array.emptyByteArray), new StringBuilder)) { case ((feed, text), byte) =>
              Sync.defer {
                val nextFeed = feedLine(
                  feed,
                  byte,
                  line => if text.length < maxCapturedStderrChars then text.append(line).append('\n')
                )
                (nextFeed, text)
              }
            }
          )
        )
        code                          <- proc.waitFor
        (outFeed, findings, failures) <- outFiber.get
        (errFeed, stderrText)         <- errFiber.get
        finalFailures = flushFailures(outFeed, findings, failures, witness)
        _ <- Sync.defer(flushStderr(errFeed, stderrText))
      yield AstGrepRun(findings.toList, code.toInt, stderrText.toString, finalFailures)
    }

  private def flushFailures(feed: LineFeed, findings: ListBuffer[Finding], failures: Int, witness: String): Int =
    if feed.buffer.nonEmpty then
      failures + onFindingLine(new String(feed.buffer, StandardCharsets.UTF_8), witness, findings)
    else failures

  private def flushStderr(feed: LineFeed, text: StringBuilder): Unit =
    val _ =
      if feed.buffer.nonEmpty && text.length < maxCapturedStderrChars then
        text.append(new String(feed.buffer, StandardCharsets.UTF_8)).append('\n')
      else text
    ()
end AstGrepRunner
