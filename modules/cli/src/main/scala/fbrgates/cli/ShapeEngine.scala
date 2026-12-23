package fbrgates.cli

import fbrgates.rules.Severity
import kyo.*

import java.nio.file.{Path as JavaPath, Paths}

final case class ShapeRun(
    findings: List[Finding],
    diagnostics: List[String],
    warningLines: List[String],
    isEngineFailed: Boolean
)

object ShapeEngine:

  val overrideEnvironmentVariable: String = "FBR_GATES_AST_GREP"

  def overrideWarning(path: String): String =
    s"fbr-gates: warning: $overrideEnvironmentVariable=$path overrides the embedded engine; this run does not represent the pinned engine (ast-grep ${GateVersion.astGrepVersion})"

  def run(files: List[String])(using Frame): ShapeRun < (Async & Sync) =
    for
      invocationDir <- Sync.defer(Path(Paths.get("").toAbsolutePath.normalize().toString))
      repoRoot = RepoDiscovery.findRepoRoot(toJavaPath(invocationDir))
      childArgsResult <- resolveChildArgs(files, invocationDir, repoRoot)
      result <- childArgsResult match
        case Result.Failure(missing) =>
          Sync.defer(ShapeRun(Nil, List(s"fbr-gates: shape file not found: $missing"), Nil, isEngineFailed = true))
        case Result.Success(childArgs) => runWithEngine(Path(repoRoot.toString), childArgs)
    yield result

  private def toJavaPath(path: Path): JavaPath = Paths.get(path.toString)

  private def runWithEngine(repoRoot: Path, childArgs: List[String])(using Frame): ShapeRun < (Async & Sync) =
    for
      overridePath <-
        System.env[String](overrideEnvironmentVariable).map(_.filter(_.trim.nonEmpty).map(_.trim))
      result <- overridePath.fold(runEmbedded(repoRoot, childArgs))(path => runOverride(path, repoRoot, childArgs))
    yield result

  private def runOverride(path: String, repoRoot: Path, childArgs: List[String])(using
      Frame
  ): ShapeRun < (Async & Sync) =
    val warning    = overrideWarning(path)
    val enginePath = Path(path)
    for
      exists <-
        Abort.run[FileSystemException](Path.runReadOnly(enginePath.isRegularFile)).map {
          case Result.Success(b) => b
          case Result.Failure(_) => false
          case Result.Panic(t)   => throw t
        }
      result <-
        if !exists then
          Sync.defer(
            ShapeRun(
              Nil,
              List(s"fbr-gates: $overrideEnvironmentVariable override does not exist: $path"),
              List(warning),
              isEngineFailed = true
            )
          )
        else
          EmbeddedEngine.ensureRules().flatMap {
            case Result.Failure(error) =>
              Sync.defer(ShapeRun(Nil, List(error.diagnostic), List(warning), isEngineFailed = true))
            case Result.Success(rules) =>
              runEngine(
                enginePath,
                rules.configPath,
                repoRoot,
                childArgs,
                "ast-grep@FBR_GATES_AST_GREP-override",
                List(warning)
              )
          }
    yield result
    end for
  end runOverride

  private def runEmbedded(repoRoot: Path, childArgs: List[String])(using Frame): ShapeRun < (Async & Sync) =
    Platform.current.flatMap { platform =>
      EmbeddedEngine.ensureEngine(platform).flatMap {
        case Result.Failure(error) => Sync.defer(ShapeRun(Nil, List(error.diagnostic), Nil, isEngineFailed = true))
        case Result.Success(extracted) =>
          runEngine(
            extracted.enginePath,
            extracted.configPath,
            repoRoot,
            childArgs,
            s"ast-grep@${GateVersion.astGrepVersion}",
            Nil
          )
      }
    }

  private def runEngine(
      enginePath: Path,
      configPath: Path,
      repoRoot: Path,
      childArgs: List[String],
      witness: String,
      warningLines: List[String]
  )(using Frame): ShapeRun < (Async & Sync) =
    AstGrepRunner.run(enginePath, configPath, repoRoot, childArgs, witness).map { run =>
      if run.parseFailureCount > 0 then
        ShapeRun(
          Nil,
          List(
            s"fbr-gates: could not parse ast-grep JSON stream (${run.parseFailureCount} malformed line(s)); engine unavailable"
          ),
          warningLines,
          isEngineFailed = true
        )
      else if run.exitCode != 0 && !(run.exitCode == 1 && run.findings.exists(_.severity == Severity.Error)) then
        val stderrLines = run.stderr.trim.linesIterator.filter(_.nonEmpty).toList
        val diagnosticLines =
          if stderrLines.isEmpty then List("fbr-gates: ast-grep failed with no stderr output")
          else stderrLines
        ShapeRun(
          run.findings,
          List(s"fbr-gates: ast-grep exited ${run.exitCode} (engine failure); stderr follows") ++ diagnosticLines,
          warningLines,
          isEngineFailed = true
        )
      else ShapeRun(run.findings, Nil, warningLines, isEngineFailed = false)
    }

  private def resolveChildArgs(files: List[String], invocationDir: Path, repoRoot: JavaPath)(using
      Frame
  ): Result[String, List[String]] < Sync =
    val checks = files.map { file =>
      val resolved = if Paths.get(file).isAbsolute then Path(file) else invocationDir / file
      Abort.run[FileSystemException](Path.runReadOnly(resolved.exists)).map {
        case Result.Success(exists) => if exists then Absent else Present(file)
        case Result.Failure(_)      => Present(file)
        case Result.Panic(t)        => throw t
      }
    }
    val start: Maybe[String] < Sync = Sync.defer(Absent)
    checks
      .foldLeft(start) { (acc, check) =>
        acc.flatMap { accValue =>
          accValue.fold(check)(_ => Sync.defer(accValue))
        }
      }
      .map { missing =>
        missing.fold {
          Result.succeed(files.map { file =>
            val resolved =
              if Paths.get(file).isAbsolute then Paths.get(file).normalize()
              else toJavaPath(invocationDir).resolve(file).normalize()
            RepoDiscovery.childPathArg(resolved, repoRoot)
          })
        } { file =>
          Result.fail(file)
        }
      }
  end resolveChildArgs
end ShapeEngine
