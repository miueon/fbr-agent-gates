package fbrgates.cli

import java.io.BufferedReader
import java.io.InputStreamReader
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import scala.collection.mutable.ListBuffer
import scala.util.Try

object ErrorProneChildLauncher:

  val workerCommand: String = "__error_prone_worker"
  val markerEnvironmentVariable: String = "FBR_GATES_ERROR_PRONE_WORKER"
  val markerValue: String = "1"
  val javaOverrideEnvironmentVariable: String = "FBR_GATES_ERROR_PRONE_JAVA"

  val requiredFlags: List[String] = List(
    "--add-exports=jdk.compiler/com.sun.tools.javac.api=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.file=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.main=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.model=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.processing=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.parser=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.tree=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.util=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.code=ALL-UNNAMED",
    "--add-exports=jdk.compiler/com.sun.tools.javac.comp=ALL-UNNAMED",
    "--sun-misc-unsafe-memory-access=allow",
  )

  def requiredFlagsDescription: String = requiredFlags.mkString(" ")

  def jdkDescription: String =
    val version = Option(System.getProperty("java.version")).filter(_.trim.nonEmpty).getOrElse("unknown")
    val home = Option(System.getProperty("java.home")).filter(_.trim.nonEmpty).getOrElse("unknown")
    s"JDK $version (java.home=$home)"

  def javaExecutable: String =
    Option(System.getenv(javaOverrideEnvironmentVariable)).map(_.trim).filter(_.nonEmpty) match
      case Some(overrideExecutable) => overrideExecutable
      case None =>
        Option(System.getProperty("java.home")).filter(_.trim.nonEmpty) match
          case Some(home) => Paths.get(home, "bin", "java").toString
          case None       => "java"

  def selfJar: Option[Path] =
    val location = Try(Option(getClass.getProtectionDomain.getCodeSource).flatMap(source => Option(source.getLocation))).toOption.flatten
    location.flatMap { url =>
      Try(Paths.get(url.toURI)).toOption.filter(path => Files.isRegularFile(path) && path.toString.endsWith(".jar"))
    }

  final case class ChildResult(exitCode: Int, stdoutLines: List[String], stderrLines: List[String])

  def launch(args: List[String], jar: Path): Either[String, ChildResult] =
    val command = List(javaExecutable) ++ requiredFlags ++ List("-jar", jar.toString, workerCommand) ++ args
    val builder = new ProcessBuilder(command*)
    builder.redirectErrorStream(false)
    builder.environment().put(markerEnvironmentVariable, markerValue)
    try
      val process = builder.start()
      val stdoutLines = ListBuffer.empty[String]
      val stderrLines = ListBuffer.empty[String]
      val stdoutThread = drainThread(process.getInputStream, stdoutLines)
      val stderrThread = drainThread(process.getErrorStream, stderrLines)
      stdoutThread.start()
      stderrThread.start()
      var exitCode = -1
      try exitCode = process.waitFor()
      finally
        if process.isAlive then process.destroyForcibly()
      joinThread(stdoutThread)
      joinThread(stderrThread)
      Right(ChildResult(exitCode, stdoutLines.synchronized { stdoutLines.toList }, stderrLines.synchronized { stderrLines.toList }))
    catch
      case error: Exception => Left(s"${error.getClass.getSimpleName}: ${Option(error.getMessage).getOrElse("")}".trim)

  private def drainThread(stream: java.io.InputStream, sink: ListBuffer[String]): Thread =
    val thread = new Thread(() =>
      val reader = BufferedReader(InputStreamReader(stream, StandardCharsets.UTF_8))
      var line = reader.readLine()
      while line != null do
        sink.synchronized { sink += line }
        line = reader.readLine()
      reader.close()
    )
    thread.setDaemon(true)
    thread

  private def joinThread(thread: Thread): Unit =
    try thread.join(10000)
    catch case _: InterruptedException => Thread.currentThread().interrupt()
