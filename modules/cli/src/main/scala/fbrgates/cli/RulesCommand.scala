package fbrgates.cli
import caseapp.core.parser.Parser
import fbrgates.rules.{EngineId, LedgerStatus, RuleCorpus, RuleLedger}
import kyo.*

import java.nio.charset.StandardCharsets
import scala.collection.mutable.ListBuffer

final case class RulesListOptions(engine: List[String] = Nil)

object RulesCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates rules list [--engine ast-grep|java-lint|error-prone]",
      "       fbr-gates rules test",
      "",
      "list prints every packaged ledger row as <id> <engine> <severity> <status> plus a",
      "counts line; --engine restricts the listing to one engine. Use it to discover the",
      "rule ids accepted by --rules.",
      "",
      "test runs the packaged ast-grep corpus regression cases and ledger consistency",
      "checks for the ast-grep rules. It takes no options.",
      "",
      "Examples:",
      "  ./lint.sh rules list",
      "  ./lint.sh rules list --engine error-prone",
      "  ./lint.sh rules test",
      ""
    ) ++ CliArgs.exitCodeLines

  def run(args: List[String])(using Frame): CliOutcome < Async = args match
    case Nil                       => Sync.defer(CliOutcome(ExitCodes.Clean, usageLines, Nil))
    case "--help" :: _ | "-h" :: _ => Sync.defer(CliOutcome(ExitCodes.Clean, usageLines, Nil))
    case "list" :: rest            => Sync.defer(list(rest))
    case "test" :: rest            => test(rest)
    case head :: _ => Sync.defer(CliArgs.usageOutcome(s"unknown rules subcommand $head (expected list|test)"))

  private def parseEngineFilter(args: List[String]): Result[CliOutcome, Maybe[EngineId]] =
    if CliParsing.containsHelpToken(args) then Result.fail(CliArgs.helpOutcome(usageLines))
    else
      CliParsing.parse(args, Parser[RulesListOptions]).flatMap { (options, remaining) =>
        if remaining.nonEmpty then Result.fail(CliArgs.usageOutcome(s"unknown option ${remaining.head}"))
        else
          options.engine.foldLeft(Absent: Maybe[String])((_, value) => Present(value)) match
            case Present(value) => CliArgs.parseEngineValue(value).map(Present(_))
            case Absent         => Result.succeed(Absent)
      }

  private def list(args: List[String]): CliOutcome =
    parseEngineFilter(args) match
      case Result.Failure(outcome) => outcome
      case Result.Success(engineFilter) =>
        RuleLedger.packagedRows() match
          case Absent =>
            CliOutcome(
              ExitCodes.EngineUnavailable,
              Nil,
              List(
                s"fbr-gates: packaged rule ledger resource ${RuleLedger.resourcePath} is missing; engine unavailable"
              )
            )
          case Present(rows) =>
            val defects = RuleLedger.validateRows(rows) ++ RuleLedger.duplicateLiveDefects(rows)
            if defects.nonEmpty then CliOutcome(ExitCodes.Usage, Nil, defects)
            else
              val shown = engineFilter match
                case Present(engine) => rows.filter(_.engine == engine)
                case Absent          => rows
              val rowLines =
                shown.map(row => s"${row.ruleId} ${row.engine.render} ${row.severity.render} ${row.status.render}")
              val (total, live, retired) = RuleLedger.counts(shown)
              val summary                = List(s"$total rows, $live live, $retired retired")
              CliOutcome(ExitCodes.Clean, rowLines ++ summary, Nil)

  private def test(args: List[String])(using Frame): CliOutcome < Async =
    args match
      case Nil                       => runTestSuite()
      case "--help" :: _ | "-h" :: _ => Sync.defer(CliOutcome(ExitCodes.Clean, usageLines, Nil))
      case head :: _                 => Sync.defer(CliArgs.usageOutcome(s"unknown option $head for rules test"))

  private def idOfYaml(bytes: Array[Byte]): Maybe[String] =
    Maybe
      .fromOption(
        new String(bytes, java.nio.charset.StandardCharsets.UTF_8)
          .split("\\n")
          .iterator
          .map(_.trim)
          .collectFirst {
            case line if line.startsWith("id:") => line.substring(3).trim
          }
      )
      .filter(_.nonEmpty)

  private def activeAstGrepIds(): List[String] =
    RuleCorpus
      .listResourceDir(RuleCorpus.rulesDirResource)
      .filter(_.endsWith(".sg.yaml"))
      .flatMap { name =>
        val stem = name.stripSuffix(".sg.yaml")
        RuleCorpus
          .readResource(s"${RuleCorpus.rulesDirResource}/$name")
          .flatMap(idOfYaml)
          .filter(_ == stem)
      }
      .sorted

  private def declaredCases(): Map[String, Int] =
    val declared = scala.collection.mutable.Map.empty[String, Int]
    RuleCorpus.listResourceDir("test").filter(_.endsWith(".yml")).foreach { name =>
      RuleCorpus.readResource(s"test/$name").foreach { bytes =>
        val text = new String(bytes, java.nio.charset.StandardCharsets.UTF_8)
        val idLine = text.split("\\n").iterator.map(_.trim).collectFirst {
          case line if line.startsWith("id:") => line.substring(3).trim
        }
        idLine.foreach { id =>
          var section = ""
          var valid   = 0
          var invalid = 0
          text.split("\\n").foreach { line =>
            if line.equals("valid:") then section = "valid"
            else if line.equals("invalid:") then section = "invalid"
            else if line.startsWith("  -") then
              if section == "valid" then valid += 1
              else if section == "invalid" then invalid += 1
          }
          declared.update(id, Maybe.fromOption(declared.get(id)).getOrElse(0) + valid + invalid)
        }
      }
    }
    declared.toMap
  end declaredCases

  private def deadAstGrepIds(activeIds: List[String]): List[String] =
    activeIds.filter { id =>
      RuleCorpus
        .readResource(s"test/__snapshots__/$id-snapshot.yml")
        .map(bytes => new String(bytes, java.nio.charset.StandardCharsets.UTF_8).contains("snapshots: {}"))
        .getOrElse(false)
    }

  private def runTestSuite()(using Frame): CliOutcome < Async =
    val failures  = ListBuffer.empty[String]
    val activeIds = activeAstGrepIds()
    if activeIds.isEmpty then failures += "ast-grep: no active rules found in packaged corpus"
    val declared = declaredCases()
    activeIds.foreach { id =>
      if !declared.contains(id) then
        failures += s"ast-grep: active rule $id has no test declaration in packaged test corpus"
    }
    declared.keySet.foreach { id =>
      if !activeIds.contains(id) then failures += s"ast-grep: test declaration references unknown or retired rule $id"
    }
    val deadIds = deadAstGrepIds(activeIds)
    val liveIds = activeIds.filterNot(deadIds.contains)
    val cases   = declared.values.sum
    RuleLedger.packagedRows() match
      case Absent => failures += s"ast-grep: packaged ledger resource ${RuleLedger.resourcePath} is missing"
      case Present(rows) =>
        val liveAstGrep =
          rows.filter(row => row.engine == EngineId.AstGrep && row.status == LedgerStatus.Live).map(_.ruleId)
        activeIds.foreach { id =>
          val count = liveAstGrep.count(_ == id)
          if count == 0 then failures += s"rule-ledger: ast-grep rule $id is missing from the ledger or not live"
          else if count > 1 then failures += s"rule-ledger: ast-grep rule $id appears $count times as live"
        }
        rows.filter(row => row.engine == EngineId.AstGrep && row.status == LedgerStatus.Retired).foreach { row =>
          if activeIds.contains(row.ruleId) then
            failures += s"rule-ledger: retired ast-grep rule ${row.ruleId} still has a corpus entry"
        }
    if failures.nonEmpty then
      Sync.defer(CliOutcome(ExitCodes.FindingsAtError, Nil, failures.toList.map(line => s"fbr-gates: $line")))
    else runEngineTests(activeIds, liveIds, deadIds, cases)
  end runTestSuite

  private def runEngineTests(
      activeIds: List[String],
      liveIds: List[String],
      deadIds: List[String],
      cases: Int
  )(using Frame): CliOutcome < Async =
    for
      overridePath <-
        System.env[String](ShapeEngine.overrideEnvironmentVariable).map(_.filter(_.trim.nonEmpty).map(_.trim))
      prepared <- overridePath.fold(prepareEmbeddedTests)(path => prepareOverrideTests(path))
      outcome <- prepared match
        case Result.Failure(outcome) => Sync.defer(outcome)
        case Result.Success((enginePath, configPath, warningLines)) =>
          executeEngineTests(enginePath, configPath, warningLines, activeIds, liveIds, deadIds, cases)
    yield outcome

  private def regularFile(path: kyo.Path)(using Frame): Boolean < Sync =
    Abort.run[FileSystemException](kyo.Path.runReadOnly(path.isRegularFile)).map {
      case Result.Success(b) => b
      case Result.Failure(_) => false
      case Result.Panic(t)   => throw t
    }

  private def prepareOverrideTests(path: String)(using Frame): Result[CliOutcome, (Path, Path, List[String])] < Sync =
    val warning = ShapeEngine.overrideWarning(path)
    regularFile(kyo.Path(path)).flatMap { exists =>
      if !exists then
        Sync.defer(
          Result.fail(
            CliOutcome(
              ExitCodes.EngineUnavailable,
              Nil,
              List(warning, s"fbr-gates: ${ShapeEngine.overrideEnvironmentVariable} override does not exist: $path")
            )
          )
        )
      else
        EmbeddedEngine.ensureRules().flatMap {
          case Result.Failure(error) =>
            Sync.defer(Result.fail(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic))))
          case Result.Success(rules) =>
            EmbeddedEngine.ensureTestCorpus().map {
              case Result.Failure(testError) =>
                Result.fail(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, testError.diagnostic)))
              case Result.Success(_) => Result.succeed((Path(path), rules.configPath, List(warning)))
            }
        }
    }
  end prepareOverrideTests

  private def prepareEmbeddedTests(using Frame): Result[CliOutcome, (Path, Path, List[String])] < Sync =
    Platform.current.flatMap { platform =>
      EmbeddedEngine.ensureEngine(platform).flatMap {
        case Result.Failure(error) =>
          Sync.defer(Result.fail(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.diagnostic))))
        case Result.Success(extracted) =>
          EmbeddedEngine.ensureTestCorpus().map {
            case Result.Failure(testError) =>
              Result.fail(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(testError.diagnostic)))
            case Result.Success(_) =>
              Result.succeed((extracted.enginePath, extracted.configPath, Nil))
          }
      }
    }

  private final case class ProcResult(exit: Int, stdout: String, stderr: String)

  private def runProcess(command: List[String], workDir: Path)(using Frame): ProcResult < Async =
    Abort.run[CommandException](collectProcess(command, workDir)).map {
      case Result.Success(result) => result
      case Result.Failure(e)      => throw e
      case Result.Panic(t)        => throw t
    }

  private def collectProcess(command: List[String], workDir: Path)(using
      Frame
  ): ProcResult < (Async & Abort[CommandException]) =
    Scope.run {
      for
        proc     <- Command(command*).cwd(workDir).spawn
        outFiber <- Fiber.init(Scope.run(proc.stdout.run))
        errFiber <- Fiber.init(Scope.run(proc.stderr.run))
        code     <- proc.waitFor
        outBytes <- outFiber.get
        errBytes <- errFiber.get
      yield ProcResult(
        code.toInt,
        new String(outBytes.toArray, StandardCharsets.UTF_8),
        new String(errBytes.toArray, StandardCharsets.UTF_8)
      )
    }

  private def executeEngineTests(
      enginePath: Path,
      configPath: Path,
      warningLines: List[String],
      activeIds: List[String],
      liveIds: List[String],
      deadIds: List[String],
      cases: Int
  )(using Frame): CliOutcome < Async =
    val configDir = configPath.parent.getOrElse(configPath)
    val failures  = ListBuffer.empty[String]
    for
      version <- runProcess(List(enginePath.toString, "--version"), configDir)
      _ =
        if !version.stdout.contains(GateVersion.astGrepVersion) then
          failures += s"ast-grep: version output '${version.stdout.trim}' does not contain pinned ${GateVersion.astGrepVersion}"
      liveMaybe <-
        if failures.isEmpty && liveIds.nonEmpty then
          runProcess(
            List(enginePath.toString, "test", "-c", configPath.toString, "--color=never", "-f", liveIds.mkString("|")),
            configDir
          ).map(Present(_))
        else Sync.defer(Absent)
      _ = liveMaybe.fold(()) { live =>
        val passedPattern = "(\\d+) passed".r
        val passedOk = passedPattern.findFirstMatchIn(live.stdout).exists(_.group(1).toIntOption.contains(liveIds.size))
        if live.exit != 0 || !passedOk then
          failures += s"ast-grep: live ast-grep test run failed (exit ${live.exit})"
          (live.stdout + "\n" + live.stderr).linesIterator
            .filter(line => line.contains("FAIL") || line.startsWith("["))
            .foreach(line => failures += s"ast-grep: ${line.trim}")
      }
      _ <- deadIds.foldLeft((Sync.defer(()): Unit < Async)) { (acc, id) =>
        acc.flatMap { _ =>
          runProcess(
            List(enginePath.toString, "test", "-c", configPath.toString, "--color=never", "-f", s"^$id$$"),
            configDir
          ).map { dead =>
            val combined = dead.stdout + dead.stderr
            if dead.exit == 0 then
              failures += s"ast-grep: dead-classified rule $id now passes; reclassify it as live and generate its snapshot"
            else if !combined.contains("[Missing]") || !combined.contains(s"FAIL $id") then
              failures += s"ast-grep: dead-classified rule $id fails in an unexpected way (exit ${dead.exit})"
          }
        }
      }
    yield
      if failures.isEmpty then
        CliOutcome(
          ExitCodes.Clean,
          List(
            s"ast-grep: ${activeIds.size} rules, $cases cases, ok (${liveIds.size} live, ${deadIds.size} dead-classified: ${deadIds.mkString(", ")})",
            "rule-ledger: ast-grep subset ok (java-lint/error-prone ledger rows are covered by just rules-test)"
          ),
          warningLines
        )
      else CliOutcome(ExitCodes.FindingsAtError, Nil, warningLines ++ failures.map(line => s"fbr-gates: $line").toList)
    end for
  end executeEngineTests
end RulesCommand
