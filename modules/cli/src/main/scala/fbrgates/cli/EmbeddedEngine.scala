package fbrgates.cli

import fbrgates.rules.RuleCorpus
import java.nio.channels.FileChannel
import java.nio.file.{AtomicMoveNotSupportedException, FileAlreadyExistsException, Files, Path, Paths, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.security.MessageDigest
import scala.util.Try

enum EngineError derives CanEqual:
  case UnsupportedPlatform(platform: String)
  case MissingEmbeddedAsset(platform: String)
  case ChecksumMismatch(asset: String, expected: String, actual: String)
  case MissingResource(path: String)
  case ExtractionFailed(reason: String)

  def diagnostic: String = this match
    case EngineError.UnsupportedPlatform(platform) =>
      Platform.unsupportedDiagnostic(platform)
    case EngineError.MissingEmbeddedAsset(platform) =>
      s"fbr-gates: embedded ast-grep asset missing for platform $platform in this artifact (no native asset was packaged; release acquisition is owned by issue 014); supported matrix: ${Platform.supportedMatrix.mkString(", ")}"
    case EngineError.ChecksumMismatch(asset, expected, actual) =>
      s"fbr-gates: checksum mismatch for $asset (expected sha256 $expected, actual sha256 $actual); refusing to run; remove the cache directory to re-extract"
    case EngineError.MissingResource(path) =>
      s"fbr-gates: embedded resource missing: $path; engine unavailable"
    case EngineError.ExtractionFailed(reason) =>
      s"fbr-gates: engine extraction failed: $reason"

final case class RulesExtraction(rulesDir: Path, configPath: Path, corpusHash: String)

final case class ExtractedEngine(
    enginePath: Path,
    rulesDir: Path,
    configPath: Path,
    platform: String,
    corpusHash: String,
    expectedSha256: String,
)

object EmbeddedEngine:

  val checksumsResource: String = "native/checksums.properties"
  val engineFileName: String = "ast-grep"
  val licenseFileName: String = "LICENSE"
  val lockFileName: String = ".extraction.lock"
  val corpusHashMarker: String = ".corpus-hash"

  def cacheRoot(environmentHome: Option[String], userHome: String): Path =
    environmentHome.filter(_.trim.nonEmpty) match
      case Some(home) => Paths.get(home.trim)
      case None       => Paths.get(userHome, ".cache", "fbr-gates")

  def cacheRoot(): Path =
    cacheRoot(Option(System.getenv("FBR_GATES_HOME")), System.getProperty("user.home"))

  def versionDir(): Path = cacheRoot().resolve(GateVersion.version)

  def platformDir(platform: String): Path = versionDir().resolve(platform)

  def rulesDir(): Path = versionDir().resolve("rules")

  def parseChecksums(text: String): Map[String, String] =
    text.linesIterator
      .map(_.trim)
      .filter(line => line.nonEmpty && !line.startsWith("#"))
      .flatMap { line =>
        val separator = line.indexOf('=')
        if separator > 0 then Some(line.substring(0, separator).trim -> line.substring(separator + 1).trim)
        else None
      }
      .toMap

  def expectedSha256(platform: String): Option[String] =
    RuleCorpus.readResource(checksumsResource).flatMap { bytes =>
      parseChecksums(new String(bytes, java.nio.charset.StandardCharsets.UTF_8)).get(platform)
    }

  def sha256Hex(path: Path): String =
    val digest = MessageDigest.getInstance("SHA-256")
    val stream = Files.newInputStream(path)
    try
      val buffer = new Array[Byte](8192)
      var read = stream.read(buffer)
      while read != -1 do
        digest.update(buffer, 0, read)
        read = stream.read(buffer)
    finally stream.close()
    digest.digest().map(byte => f"${byte & 0xff}%02x").mkString

  def ensureEngine(platform: String): Either[EngineError, ExtractedEngine] =
    if !Platform.isSupported(platform) then Left(EngineError.UnsupportedPlatform(platform))
    else
      expectedSha256(platform) match
        case None => Left(EngineError.MissingEmbeddedAsset(platform))
        case Some(expected) =>
          withExtractionLock {
            val engineResult = extractEngineLocked(platform, expected)
            val rulesResult = engineResult.flatMap(_ => extractRulesLocked())
            rulesResult.map { rules =>
              ExtractedEngine(
                enginePath = platformDir(platform).resolve(engineFileName),
                rulesDir = rules.rulesDir,
                configPath = rules.configPath,
                platform = platform,
                corpusHash = rules.corpusHash,
                expectedSha256 = expected,
              )
            }
          }

  def ensureRules(): Either[EngineError, RulesExtraction] =
    withExtractionLock(extractRulesLocked())

  def testCorpusPaths(): List[String] =
    val declarations = RuleCorpus.listResourceDir("test").filter(_.endsWith(".yml")).map(name => s"test/$name")
    val snapshots =
      RuleCorpus.listResourceDir("test/__snapshots__").filter(_.endsWith(".yml")).map(name => s"test/__snapshots__/$name")
    (declarations ++ snapshots).sorted

  def ensureTestCorpus(): Either[EngineError, Path] =
    withExtractionLock(extractTestCorpusLocked())

  private def extractTestCorpusLocked(): Either[EngineError, Path] =
    val entries = testCorpusPaths().flatMap(path => RuleCorpus.readResource(path).map(bytes => (path, bytes)))
    if entries.isEmpty then Left(EngineError.MissingResource("test"))
    else
      val hash = RuleCorpus.computeHash(entries)
      val directory = rulesDir()
      val marker = directory.resolve(".test-corpus-hash")
      val alreadyExtracted =
        Try(Files.readString(marker).trim).toOption.contains(hash) &&
          entries.forall { case (relativePath, _) => Files.exists(directory.resolve(relativePath)) }
      if alreadyExtracted then Right(directory)
      else
        val created = Try(Files.createDirectories(directory)).toOption
        created match
          case None => Left(EngineError.ExtractionFailed(s"cannot create rules directory $directory"))
          case Some(_) =>
            val failures = entries.flatMap { case (relativePath, bytes) =>
              writeAtomically(directory.resolve(relativePath), bytes)
            }
            failures.headOption match
              case Some(error) => Left(error)
              case None =>
                writeAtomically(marker, (hash + "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8)) match
                  case Some(error) => Left(error)
                  case None        => Right(directory)

  def extractedCorpusHash(rulesDir: Path): Option[String] =
    val entries = RuleCorpus.corpusFiles.flatMap { relativePath =>
      val file = rulesDir.resolve(relativePath)
      if Files.exists(file) then Try(Files.readAllBytes(file)).toOption.map(bytes => (relativePath, bytes)) else None
    }
    if entries.size == RuleCorpus.corpusFiles.size then Some(RuleCorpus.computeHash(entries)) else None


  private def withExtractionLock[A](body: => Either[EngineError, A]): Either[EngineError, A] =
    val lockResult = Try {
      Files.createDirectories(versionDir())
      val lockPath = versionDir().resolve(lockFileName)
      val channel = FileChannel.open(lockPath, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try
        val lock = channel.lock()
        try body
        finally lock.release()
      finally channel.close()
    }
    lockResult match
      case scala.util.Success(result) => result
      case scala.util.Failure(error) =>
        Left(EngineError.ExtractionFailed(String.valueOf(error.getMessage)))

  private def extractEngineLocked(platform: String, expected: String): Either[EngineError, Path] =
    val directory = platformDir(platform)
    val target = directory.resolve(engineFileName)
    val ensured = Try(Files.createDirectories(directory)).toOption
    ensured match
      case None => Left(EngineError.ExtractionFailed(s"cannot create cache directory $directory"))
      case Some(_) if Files.exists(target) =>
        val actual = sha256Hex(target)
        if actual == expected then Right(target)
        else Left(EngineError.ChecksumMismatch(target.toString, expected, actual))
      case Some(_) =>
        RuleCorpus.readResource(s"native/$platform/$engineFileName") match
          case None => Left(EngineError.MissingEmbeddedAsset(platform))
          case Some(bytes) =>
            val temp = directory.resolve(s".${engineFileName}.${ProcessHandle.current().pid()}.tmp")
            val written = Try(Files.write(temp, bytes)).toOption
            written match
              case None =>
                val _ = Try(Files.deleteIfExists(temp))
                Left(EngineError.ExtractionFailed(s"cannot write temporary engine file $temp"))
              case Some(_) =>
                val actual = sha256Hex(temp)
                if actual != expected then
                  val _ = Try(Files.deleteIfExists(temp))
                  Left(EngineError.ChecksumMismatch(temp.toString, expected, actual))
                else
                  makeExecutable(temp)
                  moveAtomically(temp, target, replaceExisting = false, expectedSha256 = Some(expected)) match
                    case Right(_) =>
                      RuleCorpus.readResource(s"native/$platform/$licenseFileName").foreach { licenseBytes =>
                        val _ = writeAtomically(directory.resolve(licenseFileName), licenseBytes)
                      }
                      Right(target)
                    case Left(error) =>
                      val _ = Try(Files.deleteIfExists(temp))
                      Left(error)

  private def extractRulesLocked(): Either[EngineError, RulesExtraction] =
    val entries = RuleCorpus.corpusEntries
    if !entries.exists(_._1 == RuleCorpus.configResource) then
      Left(EngineError.MissingResource(RuleCorpus.configResource))
    else
      val hash = RuleCorpus.computeHash(entries)
      val directory = rulesDir()
      val marker = directory.resolve(corpusHashMarker)
      val alreadyExtracted =
        Files.exists(directory.resolve(RuleCorpus.configResource)) &&
          Try(Files.readString(marker).trim).toOption.contains(hash) &&
          entries.forall { case (relativePath, _) => Files.exists(directory.resolve(relativePath)) }
      if alreadyExtracted then
        Right(RulesExtraction(directory, directory.resolve(RuleCorpus.configResource), hash))
      else
        val created = Try(Files.createDirectories(directory)).toOption
        created match
          case None => Left(EngineError.ExtractionFailed(s"cannot create rules directory $directory"))
          case Some(_) =>
            val failures = entries.flatMap { case (relativePath, bytes) =>
              writeAtomically(directory.resolve(relativePath), bytes)
            }
            failures.headOption match
              case Some(error) => Left(error)
              case None =>
                writeAtomically(marker, (hash + "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8)) match
                  case Some(error) => Left(error)
                  case None =>
                    Right(RulesExtraction(directory, directory.resolve(RuleCorpus.configResource), hash))

  private def writeAtomically(target: Path, bytes: Array[Byte]): Option[EngineError] =
    val parent = target.getParent
    val created = Try(Files.createDirectories(parent)).toOption
    created match
      case None => Some(EngineError.ExtractionFailed(s"cannot create directory $parent"))
      case Some(_) =>
        val temp = parent.resolve(s".${target.getFileName}.${ProcessHandle.current().pid()}.tmp")
        val written = Try(Files.write(temp, bytes)).toOption
        written match
          case None =>
            val _ = Try(Files.deleteIfExists(temp))
            Some(EngineError.ExtractionFailed(s"cannot write temporary file $temp"))
          case Some(_) =>
            moveAtomically(temp, target, replaceExisting = true, expectedSha256 = None) match
              case Right(_) => None
              case Left(error) =>
                val _ = Try(Files.deleteIfExists(temp))
                Some(error)

  private def moveAtomically(source: Path, target: Path, replaceExisting: Boolean, expectedSha256: Option[String]): Either[EngineError, Unit] =
    val options =
      if replaceExisting then Array[java.nio.file.CopyOption](StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      else Array[java.nio.file.CopyOption](StandardCopyOption.ATOMIC_MOVE)
    Try(Files.move(source, target, options*)) match
      case scala.util.Success(_) => Right(())
      case scala.util.Failure(_: FileAlreadyExistsException) if !replaceExisting =>
        expectedSha256.flatMap { expected =>
          if Try(sha256Hex(target)).toOption.contains(expected) then Some(()) else None
        } match
          case Some(_) => Right(())
          case None => Left(EngineError.ExtractionFailed(s"engine file already exists with differing checksum: $target"))
      case scala.util.Failure(_: AtomicMoveNotSupportedException) =>
        val fallbackOptions =
          if replaceExisting then Array[java.nio.file.CopyOption](StandardCopyOption.REPLACE_EXISTING)
          else Array.empty[java.nio.file.CopyOption]
        Try(Files.move(source, target, fallbackOptions*)) match
          case scala.util.Success(_) => Right(())
          case scala.util.Failure(error) => Left(EngineError.ExtractionFailed(String.valueOf(error.getMessage)))
      case scala.util.Failure(error) =>
        Left(EngineError.ExtractionFailed(String.valueOf(error.getMessage)))

  private def makeExecutable(path: Path): Unit =
    val _ = Try(Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rwxr-xr-x")))
    val _ = path.toFile.setExecutable(true)
