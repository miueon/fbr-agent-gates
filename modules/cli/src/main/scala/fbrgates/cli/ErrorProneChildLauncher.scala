package fbrgates.cli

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
  private val maxCapturedStderrChars: Int = 1000000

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
    try
      val stdoutLines = ListBuffer.empty[String]
      val stderrLines = ListBuffer.empty[String]
      val result = SubprocessRunner.run(
        command,
        Map(markerEnvironmentVariable -> markerValue),
        maxCapturedStderrChars,
        line => stdoutLines.synchronized { stdoutLines += line },
        line => stderrLines.synchronized { stderrLines += line },
      )
      Right(ChildResult(result.exitCode, stdoutLines.synchronized { stdoutLines.toList }, stderrLines.synchronized { stderrLines.toList }))
    catch
      case error: Exception => Left(s"${error.getClass.getSimpleName}: ${Option(error.getMessage).getOrElse("")}".trim)
