package fbrgates.cli

import fbrgates.rules.RuleCorpus
import fbrgates.rules.RuleLedger
import fbrgates.rules.LedgerStatus
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ListBuffer

object RulesCommand:

  def usageLines: List[String] =
    List(
      "Usage: fbr-gates rules list [--engine ast-grep|java-lint|error-prone]",
      "       fbr-gates rules test",
    )

  def run(args: List[String]): CliOutcome = args match
    case Nil => CliOutcome(ExitCodes.Clean, usageLines, Nil)
    case "--help" :: _ | "-h" :: _ => CliOutcome(ExitCodes.Clean, usageLines, Nil)
    case "list" :: rest => list(rest)
    case "test" :: rest => test(rest)
    case head :: _ => CliArgs.usageOutcome(s"unknown rules subcommand $head (expected list|test)")

  private def parseEngineFilter(args: List[String]): Either[CliOutcome, Option[String]] =
    var engine: Option[String] = None
    var remaining = args
    var failure: Option[CliOutcome] = None
    while remaining.nonEmpty && failure.isEmpty do
      val head = remaining.head
      remaining = remaining.tail
      if head == "--engine" then
        remaining match
          case value :: rest =>
            CliArgs.parseEngineValue(value) match
              case Left(outcome) => failure = Some(outcome)
              case Right(parsed) => engine = Some(parsed)
            remaining = rest
          case Nil => failure = Some(CliArgs.usageOutcome("--engine requires a value"))
      else if head.startsWith("--engine=") then
        CliArgs.parseEngineValue(CliArgs.inlineValue(head, "--engine")) match
          case Left(outcome) => failure = Some(outcome)
          case Right(parsed) => engine = Some(parsed)
      else if CliArgs.isHelpToken(head) then
        failure = Some(CliArgs.helpOutcome(usageLines))
      else failure = Some(CliArgs.usageOutcome(s"unknown option $head"))
    failure match
      case Some(outcome) => Left(outcome)
      case None => Right(engine)

  private def list(args: List[String]): CliOutcome =
    parseEngineFilter(args) match
      case Left(outcome) => outcome
      case Right(engineFilter) =>
        RuleLedger.packagedRows() match
          case None =>
            CliOutcome(
              ExitCodes.EngineUnavailable,
              Nil,
              List(s"fbr-gates: packaged rule ledger resource ${RuleLedger.resourcePath} is missing; engine unavailable"),
            )
          case Some(rows) =>
            val defects = RuleLedger.validateRows(rows) ++ RuleLedger.duplicateLiveDefects(rows)
            if defects.nonEmpty then CliOutcome(ExitCodes.Usage, Nil, defects)
            else
              val shown = engineFilter match
                case Some(engine) => rows.filter(_.engine == engine)
                case None         => rows
              val rowLines = shown.map(row => s"${row.ruleId} ${row.engine} ${row.severity} ${row.status.render}")
              val (total, live, retired) = RuleLedger.counts(shown)
              val summary = List(s"$total rows, $live live, $retired retired")
              CliOutcome(ExitCodes.Clean, rowLines ++ summary, Nil)

  private def test(args: List[String]): CliOutcome =
    args match
      case Nil => runTestSuite()
      case "--help" :: _ | "-h" :: _ => CliOutcome(ExitCodes.Clean, usageLines, Nil)
      case head :: _ => CliArgs.usageOutcome(s"unknown option $head for rules test")

  private def idOfYaml(bytes: Array[Byte]): Option[String] =
    new String(bytes, java.nio.charset.StandardCharsets.UTF_8)
      .split("\\n")
      .iterator
      .map(_.trim)
      .collectFirst {
        case line if line.startsWith("id:") => line.substring(3).trim
      }
      .filter(_.nonEmpty)

  private def activeAstGrepIds(): List[String] =
    RuleCorpus.listResourceDir(RuleCorpus.rulesDirResource)
      .filter(_.endsWith(".sg.yaml"))
      .flatMap { name =>
        val stem = name.stripSuffix(".sg.yaml")
        RuleCorpus.readResource(s"${RuleCorpus.rulesDirResource}/$name")
          .flatMap(idOfYaml)
          .filter(_ == stem)
      }
      .sorted

  private def declaredCases(): Map[String, Int] =
    val declared = scala.collection.mutable.Map.empty[String, Int]
    RuleCorpus.listResourceDir("test").filter(_.endsWith(".yml")).foreach { name =>
      RuleCorpus.readResource(s"test/$name").foreach { bytes =>
        val text = new String(bytes, java.nio.charset.StandardCharsets.UTF_8)
        val idLine = text.split("\\n").iterator.map(_.trim).collectFirst { case line if line.startsWith("id:") => line.substring(3).trim }
        idLine.foreach { id =>
          var section = ""
          var valid = 0
          var invalid = 0
          text.split("\\n").foreach { line =>
            if line.equals("valid:") then section = "valid"
            else if line.equals("invalid:") then section = "invalid"
            else if line.startsWith("  -") then
              if section == "valid" then valid += 1
              else if section == "invalid" then invalid += 1
          }
          declared.updateWith(id) {
            case Some(previous) => Some(previous + valid + invalid)
            case None           => Some(valid + invalid)
          }
        }
      }
    }
    declared.toMap

  private def deadAstGrepIds(activeIds: List[String]): List[String] =
    activeIds.filter { id =>
      RuleCorpus.readResource(s"test/__snapshots__/$id-snapshot.yml")
        .map(bytes => new String(bytes, java.nio.charset.StandardCharsets.UTF_8).contains("snapshots: {}"))
        .getOrElse(false)
    }

  private def runTestSuite(): CliOutcome =
    val failures = ListBuffer.empty[String]
    val activeIds = activeAstGrepIds()
    if activeIds.isEmpty then failures += "ast-grep: no active rules found in packaged corpus"
    val declared = declaredCases()
    activeIds.foreach { id =>
      if !declared.contains(id) then failures += s"ast-grep: active rule $id has no test declaration in packaged test corpus"
    }
    declared.keySet.foreach { id =>
      if !activeIds.contains(id) then failures += s"ast-grep: test declaration references unknown or retired rule $id"
    }
    val deadIds = deadAstGrepIds(activeIds)
    val liveIds = activeIds.filterNot(deadIds.contains)
    val cases = declared.values.sum
    RuleLedger.packagedRows() match
      case None => failures += s"ast-grep: packaged ledger resource ${RuleLedger.resourcePath} is missing"
      case Some(rows) =>
        val liveAstGrep = rows.filter(row => row.engine == "ast-grep" && row.status == LedgerStatus.Live).map(_.ruleId)
        activeIds.foreach { id =>
          val count = liveAstGrep.count(_ == id)
          if count == 0 then failures += s"rule-ledger: ast-grep rule $id is missing from the ledger or not live"
          else if count > 1 then failures += s"rule-ledger: ast-grep rule $id appears $count times as live"
        }
        rows.filter(row => row.engine == "ast-grep" && row.status == LedgerStatus.Retired).foreach { row =>
          if activeIds.contains(row.ruleId) then
            failures += s"rule-ledger: retired ast-grep rule ${row.ruleId} still has a corpus entry"
        }
    if failures.nonEmpty then
      CliOutcome(ExitCodes.FindingsAtError, Nil, failures.toList.map(line => s"fbr-gates: $line"))
    else
      runEngineTests(activeIds, liveIds, deadIds, cases)

  private def runEngineTests(
      activeIds: List[String],
      liveIds: List[String],
      deadIds: List[String],
      cases: Int,
  ): CliOutcome =
    val overridePath =
      Option(System.getenv(ShapeEngine.overrideEnvironmentVariable)).filter(_.trim.nonEmpty).map(_.trim)
    val prepared: Either[CliOutcome, (Path, Path, List[String])] = overridePath match
      case Some(path) =>
        val warning = ShapeEngine.overrideWarning(path)
        val enginePath = Paths.get(path)
        if !Files.isRegularFile(enginePath) then
          Left(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, s"fbr-gates: ${ShapeEngine.overrideEnvironmentVariable} override does not exist: $path")))
        else
          EmbeddedEngine.ensureRules() match
            case Left(error) => Left(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, error.diagnostic)))
            case Right(rules) =>
              EmbeddedEngine.ensureTestCorpus() match
                case Left(testError) => Left(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(warning, testError.diagnostic)))
                case Right(_) => Right((enginePath, rules.configPath, List(warning)))
      case None =>
        val platform = Platform.current
        EmbeddedEngine.ensureEngine(platform) match
          case Left(error) => Left(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(error.diagnostic)))
          case Right(extracted) =>
            EmbeddedEngine.ensureTestCorpus() match
              case Left(testError) => Left(CliOutcome(ExitCodes.EngineUnavailable, Nil, List(testError.diagnostic)))
              case Right(_) => Right((extracted.enginePath, extracted.configPath, Nil))
    prepared match
      case Left(outcome) => outcome
      case Right((enginePath, configPath, warningLines)) =>
        executeEngineTests(enginePath, configPath, warningLines, activeIds, liveIds, deadIds, cases)

  private final case class ProcResult(exit: Int, stdout: String, stderr: String)

  private def runProcess(command: List[String], workDir: Path): ProcResult =
    val stdoutText = new StringBuilder
    val result = SubprocessRunner.run(
      command,
      workDir,
      Map.empty,
      Int.MaxValue,
      line =>
        stdoutText.synchronized {
          stdoutText.append(line).append('\n')
          ()
        },
      _ => (),
    )
    ProcResult(result.exitCode, stdoutText.synchronized { stdoutText.toString }, result.stderrText)

  private def executeEngineTests(
      enginePath: Path,
      configPath: Path,
      warningLines: List[String],
      activeIds: List[String],
      liveIds: List[String],
      deadIds: List[String],
      cases: Int,
  ): CliOutcome =
    val configDir = configPath.getParent
    val failures = ListBuffer.empty[String]
    val version = runProcess(List(enginePath.toString, "--version"), configDir)
    if !version.stdout.contains(GateVersion.astGrepVersion) then
      failures += s"ast-grep: version output '${version.stdout.trim}' does not contain pinned ${GateVersion.astGrepVersion}"
    if failures.isEmpty && liveIds.nonEmpty then
      val live = runProcess(
        List(enginePath.toString, "test", "-c", configPath.toString, "--color=never", "-f", liveIds.mkString("|")),
        configDir,
      )
      val passedPattern = "(\\d+) passed".r
      val passedOk = passedPattern.findFirstMatchIn(live.stdout).exists(_.group(1).toIntOption.contains(liveIds.size))
      if live.exit != 0 || !passedOk then
        failures += s"ast-grep: live ast-grep test run failed (exit ${live.exit})"
        (live.stdout + "\n" + live.stderr).linesIterator
          .filter(line => line.contains("FAIL") || line.startsWith("["))
          .foreach(line => failures += s"ast-grep: ${line.trim}")
    deadIds.foreach { id =>
      val dead = runProcess(
        List(enginePath.toString, "test", "-c", configPath.toString, "--color=never", "-f", s"^$id$$"),
        configDir,
      )
      val combined = dead.stdout + dead.stderr
      if dead.exit == 0 then
        failures += s"ast-grep: dead-classified rule $id now passes; reclassify it as live and generate its snapshot"
      else if !combined.contains("[Missing]") || !combined.contains(s"FAIL $id") then
        failures += s"ast-grep: dead-classified rule $id fails in an unexpected way (exit ${dead.exit})"
    }
    if failures.isEmpty then
      CliOutcome(
        ExitCodes.Clean,
        List(
          s"ast-grep: ${activeIds.size} rules, $cases cases, ok (${liveIds.size} live, ${deadIds.size} dead-classified: ${deadIds.mkString(", ")})",
          "rule-ledger: ast-grep subset ok (java-lint/error-prone ledger rows are covered by just rules-test)",
        ),
        warningLines,
      )
    else
      CliOutcome(ExitCodes.FindingsAtError, Nil, warningLines ++ failures.map(line => s"fbr-gates: $line").toList)



