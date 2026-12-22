package fbrgates.cli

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
    val findings = ListBuffer.empty[Finding]
    var parseFailureCount = 0
    val result = SubprocessRunner.run(
      command,
      repoRoot,
      Map.empty,
      maxCapturedStderrChars,
      line =>
        if line.trim.nonEmpty then
          AstGrepFinding.parseLine(line, witness) match
            case Some(finding) =>
              findings.synchronized {
                findings += finding
              }
            case None =>
              findings.synchronized {
                parseFailureCount += 1
              },
      _ => (),
    )
    val capturedFindings = findings.synchronized { findings.toList }
    val capturedParseFailures = findings.synchronized { parseFailureCount }
    AstGrepRun(capturedFindings, result.exitCode, result.stderrText, capturedParseFailures)