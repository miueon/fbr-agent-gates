package fbrgates.cli

import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets
import java.nio.file.Path

object SubprocessRunner:

  final case class Result(exitCode: Int, stderrText: String)

  def run(
      command: List[String],
      workingDirectory: Path,
      environment: Map[String, String],
      maxCapturedStderrChars: Int,
      onStdoutLine: String => Unit,
      onStderrLine: String => Unit
  ): Result =
    execute(
      command,
      builder => builder.directory(workingDirectory.toFile),
      environment,
      maxCapturedStderrChars,
      onStdoutLine,
      onStderrLine
    )

  def run(
      command: List[String],
      environment: Map[String, String],
      maxCapturedStderrChars: Int,
      onStdoutLine: String => Unit,
      onStderrLine: String => Unit
  ): Result =
    execute(command, _ => (), environment, maxCapturedStderrChars, onStdoutLine, onStderrLine)

  private def execute(
      command: List[String],
      configureBuilder: ProcessBuilder => Unit,
      environment: Map[String, String],
      maxCapturedStderrChars: Int,
      onStdoutLine: String => Unit,
      onStderrLine: String => Unit
  ): Result =
    val builder = new ProcessBuilder(command*)
    configureBuilder(builder)
    builder.redirectErrorStream(false)
    environment.foreach { case (name, value) => builder.environment().put(name, value) }
    val process      = builder.start()
    val stderrText   = new StringBuilder
    val stdoutThread = lineThread(process.getInputStream, onStdoutLine)
    val stderrThread = new Thread(() =>
      val reader = BufferedReader(InputStreamReader(process.getErrorStream, StandardCharsets.UTF_8))
      var line   = reader.readLine()
      while line != null do
        onStderrLine(line)
        stderrText.synchronized {
          if stderrText.length < maxCapturedStderrChars then stderrText.append(line).append('\n')
        }
        line = reader.readLine()
      reader.close()
    )
    stderrThread.setDaemon(true)
    stdoutThread.start()
    stderrThread.start()
    var exitCode = -1
    try exitCode = process.waitFor()
    finally
      if process.isAlive then process.destroyForcibly()
    joinDrainThread(stdoutThread)
    joinDrainThread(stderrThread)
    Result(exitCode, stderrText.synchronized { stderrText.toString })
  end execute

  private def lineThread(stream: java.io.InputStream, onLine: String => Unit): Thread =
    val thread = new Thread(() =>
      val reader = BufferedReader(InputStreamReader(stream, StandardCharsets.UTF_8))
      var line   = reader.readLine()
      while line != null do
        onLine(line)
        line = reader.readLine()
      reader.close()
    )
    thread.setDaemon(true)
    thread

  private def joinDrainThread(thread: Thread): Unit =
    try thread.join(10000)
    catch case _: InterruptedException => Thread.currentThread().interrupt()
end SubprocessRunner
