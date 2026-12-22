package fbrgates.cli

import java.io.BufferedReader
import java.io.InputStreamReader
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable.ListBuffer

object RepoDiscovery:

  def findRepoRoot(start: Path): Path =
    val absoluteStart = start.toAbsolutePath.normalize()
    val candidates = Iterator.iterate(absoluteStart)(_.getParent).takeWhile(_ != null)
    candidates.find(directory => Files.exists(directory.resolve(".git"))).getOrElse(absoluteStart)

  def childPathArg(absolutePath: Path, repoRoot: Path): String =
    val normalizedAbsolute = absolutePath.toAbsolutePath.normalize()
    val normalizedRoot = repoRoot.toAbsolutePath.normalize()
    if normalizedAbsolute.startsWith(normalizedRoot) then
      val relative = normalizedRoot.relativize(normalizedAbsolute).toString.replace('\\', '/')
      if relative.isEmpty then "." else relative
    else normalizedAbsolute.toString.replace('\\', '/')

final case class AstGrepRun(findings: List[Finding], exitCode: Int, stderr: String, parseFailureCount: Int)

object AstGrepRunner:

  private val maxCapturedStderrChars: Int = 1000000

  def run(
      enginePath: Path,
      configPath: Path,
      repoRoot: Path,
      childArgs: List[String],
      witness: String,
  ): AstGrepRun =
    val command = List(enginePath.toString, "scan", "--config", configPath.toString, "--json=stream", "--color=never") ++ childArgs
    val builder = new ProcessBuilder(command*)
    builder.directory(repoRoot.toFile)
    builder.redirectErrorStream(false)
    val process = builder.start()
    val findings = ListBuffer.empty[Finding]
    var parseFailureCount = 0
    val stderrText = new StringBuilder
    val stdoutThread = new Thread(() =>
      val reader = BufferedReader(InputStreamReader(process.getInputStream, StandardCharsets.UTF_8))
      var line = reader.readLine()
      while line != null do
        if line.trim.nonEmpty then
          AstGrepFinding.parseLine(line, witness) match
            case Some(finding) =>
              findings.synchronized {
                findings += finding
              }
            case None =>
              findings.synchronized {
                parseFailureCount += 1
              }
        line = reader.readLine()
      reader.close()
    )
    val stderrThread = new Thread(() =>
      val reader = BufferedReader(InputStreamReader(process.getErrorStream, StandardCharsets.UTF_8))
      var line = reader.readLine()
      while line != null do
        stderrText.synchronized {
          if stderrText.length < maxCapturedStderrChars then stderrText.append(line).append('\n')
        }
        line = reader.readLine()
      reader.close()
    )
    stdoutThread.setDaemon(true)
    stderrThread.setDaemon(true)
    stdoutThread.start()
    stderrThread.start()
    var exitCode = -1
    try exitCode = process.waitFor()
    finally
      if process.isAlive then process.destroyForcibly()
    try stdoutThread.join(10000)
    catch case _: InterruptedException => Thread.currentThread().interrupt()
    try stderrThread.join(10000)
    catch case _: InterruptedException => Thread.currentThread().interrupt()
    val capturedFindings = findings.synchronized { findings.toList }
    val capturedParseFailures = findings.synchronized { parseFailureCount }
    val capturedStderr = stderrText.synchronized { stderrText.toString }
    AstGrepRun(capturedFindings, exitCode, capturedStderr, capturedParseFailures)