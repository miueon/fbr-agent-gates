package fbrgates.cli
import com.mylocal.errorprone.ErrorProneChildPolicy
import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.MapHasAsScala

object ErrorProneChildLauncher:

  val workerCommand: String                   = "__error_prone_worker"
  val markerEnvironmentVariable: String       = "FBR_GATES_ERROR_PRONE_WORKER"
  val markerValue: String                     = "1"
  val javaOverrideEnvironmentVariable: String = "FBR_GATES_ERROR_PRONE_JAVA"
  val planOverrideEnvironmentVariable: String = "FBR_GATES_ERROR_PRONE_PLAN_OVERRIDE"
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
    "--sun-misc-unsafe-memory-access=allow"
  )

  def requiredFlagsDescription: String = requiredFlags.mkString(" ")

  def jdkDescription(using Frame): String < Sync =
    for
      version <- System.property[String]("java.version")
      home    <- System.property[String]("java.home")
    yield s"JDK ${version.filter(_.trim.nonEmpty).getOrElse("unknown")} (java.home=${home.filter(_.trim.nonEmpty).getOrElse("unknown")})"

  def javaExecutable(using Frame): String < Sync =
    System.env[String](javaOverrideEnvironmentVariable).flatMap { overrideValue =>
      overrideValue.map(_.trim).filter(_.nonEmpty).fold(javaHomeExecutable)(executable => Sync.defer(executable))
    }

  private def javaHomeExecutable(using Frame): String < Sync =
    System.property[String]("java.home").map { home =>
      home.filter(_.trim.nonEmpty).fold("java")(value => Paths.get(value, "bin", "java").toString)
    }

  def selfJar: Maybe[kyo.Path] =
    val location =
      Result
        .catching[Throwable](
          Maybe(getClass.getProtectionDomain.getCodeSource).flatMap(source => Maybe(source.getLocation))
        )
        .toMaybe
        .flatten
    location.flatMap { url =>
      Result
        .catching[Throwable](Paths.get(url.toURI))
        .toMaybe
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".jar"))
        .map(path => kyo.Path(path.toString))
    }

  final case class ChildResult(exitCode: Int, stdoutLines: List[String], stderrLines: List[String])

  def launch(
      args: List[String],
      jar: kyo.Path,
      workDir: Maybe[kyo.Path] = Absent,
      childPlan: Maybe[String] = Absent
  )(using
      Frame
  ): Result[String, ChildResult] < (Async & Sync) =
    javaExecutable.flatMap { executable =>
      Abort.run[CommandException](collectChild(executable, args, jar, workDir, childPlan)).map {
        case Result.Success(child)          => Result.succeed(child)
        case Result.Failure(error)          => Result.fail(spawnErrorText(error))
        case Result.Panic(error: Exception) => Result.fail(spawnErrorText(error))
        case Result.Panic(t)                => throw t
      }
    }

  private def spawnErrorText(error: Throwable): String =
    s"${error.getClass.getSimpleName}: ${Maybe(error.getMessage).getOrElse("")}".trim

  private def collectChild(
      executable: String,
      args: List[String],
      jar: kyo.Path,
      workDir: Maybe[kyo.Path],
      childPlan: Maybe[String]
  )(using
      Frame
  ): ChildResult < (Async & Abort[CommandException]) =
    val planEnv = childPlan match
      case Present(payload) => Map(ErrorProneChildPolicy.environmentVariable -> payload)
      case Absent           => Map.empty
    val rawOverride = java.lang.System.getenv(planOverrideEnvironmentVariable)
    val overrideEnv =
      if rawOverride == null then Map.empty[String, String]
      else if rawOverride.trim == "__ABSENT__" then Map.empty[String, String]
      else Map(ErrorProneChildPolicy.environmentVariable -> rawOverride)
    val planForChild =
      if rawOverride == null then planEnv
      else if rawOverride.trim == "__ABSENT__" then Map.empty[String, String]
      else overrideEnv
    val parentEnv = java.lang.System
      .getenv()
      .asScala
      .toMap
      .removedAll(
        List(ErrorProneChildPolicy.environmentVariable, planOverrideEnvironmentVariable)
      )
    val childEnv = parentEnv ++ Map(markerEnvironmentVariable -> markerValue) ++ planForChild
    val base = Command((List(executable) ++ requiredFlags ++ List("-jar", jar.toString, workerCommand) ++ args)*)
      .envReplace(childEnv)
    val command = workDir match
      case Present(dir) => base.cwd(dir)
      case Absent       => base
    Scope.run {
      for
        proc     <- command.spawn
        outFiber <- Fiber.init(Scope.run(proc.stdout.run))
        errFiber <- Fiber.init(Scope.run(proc.stderr.run))
        code     <- proc.waitFor
        outBytes <- outFiber.get
        errBytes <- errFiber.get
      yield ChildResult(code.toInt, linesOf(outBytes), linesOf(errBytes))
    }
  end collectChild

  private def linesOf(bytes: Chunk[Byte]): List[String] =
    new String(bytes.toArray, StandardCharsets.UTF_8).linesIterator.toList
end ErrorProneChildLauncher
