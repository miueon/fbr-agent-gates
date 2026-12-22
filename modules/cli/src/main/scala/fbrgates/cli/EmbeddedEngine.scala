package fbrgates.cli

import fbrgates.rules.RuleCorpus
import java.nio.channels.FileChannel
import java.nio.file.{AtomicMoveNotSupportedException, FileAlreadyExistsException, Files, Path, Paths, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.security.MessageDigest
import java.util.zip.ZipFile
import kyo.Maybe
import scala.util.Try

enum EngineError derives CanEqual:
  case UnsupportedPlatform(platform: String)
  case MissingEmbeddedAsset(platform: String)
  case ChecksumMismatch(asset: String, expected: String, actual: String)
  case NativeJarChecksumMismatch(asset: String, expected: String, actual: String)
  case NativeSelectionFailed(reason: String)
  case ManifestMismatch(reason: String)
  case MissingResource(path: String)
  case ExtractionFailed(reason: String)

  def diagnostic: String = this match
    case EngineError.UnsupportedPlatform(platform) =>
      Platform.unsupportedDiagnostic(platform)
    case EngineError.MissingEmbeddedAsset(platform) =>
      s"fbr-gates: no embedded ast-grep checksum for platform $platform in this artifact and no verified native archive could be selected; supported matrix: ${Platform.supportedMatrix.mkString(", ")}; engine unavailable"
    case EngineError.ChecksumMismatch(asset, expected, actual) =>
      s"fbr-gates: checksum mismatch for $asset (expected sha256 $expected, actual sha256 $actual); refusing to run; remove the cache directory to re-extract"
    case EngineError.NativeJarChecksumMismatch(asset, expected, actual) =>
      s"fbr-gates: native archive checksum mismatch for $asset (expected sha256 $expected, actual sha256 $actual); refusing to run; the previously verified cache is untouched"
    case EngineError.NativeSelectionFailed(reason) =>
      reason
    case EngineError.ManifestMismatch(reason) =>
      s"fbr-gates: release manifest verification failed: $reason; refusing to run; the previously verified cache is untouched"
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
    nativeSource: String,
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

  def engineBinaryName(platform: String): String =
    if platform.startsWith("windows-") then "ast-grep.exe" else "ast-grep"

  def embeddedChecksums(): Map[String, String] =
    RuleCorpus.readResource(checksumsResource) match
      case Some(bytes) => parseChecksums(new String(bytes, java.nio.charset.StandardCharsets.UTF_8))
      case None => Map.empty

  def nativeJarExpectedSha256(platform: String): Maybe[String] =
    embeddedChecksums().get(s"native-jar:$platform") match
      case Some(expected) => Maybe.Present(expected)
      case None => Maybe.Absent

  def mainJarPath(): Maybe[Path] =
    Try(Paths.get(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)) match
      case scala.util.Success(path) if Files.isRegularFile(path) && path.toString.endsWith(".jar") =>
        Maybe.Present(path)
      case _ => Maybe.Absent

  private def siblingFile(fileName: String): Maybe[Path] =
    mainJarPath() match
      case Maybe.Present(jar) =>
        val candidate = jar.getParent.resolve(fileName)
        if Files.isRegularFile(candidate) then Maybe.Present(candidate) else Maybe.Absent
      case Maybe.Absent => Maybe.Absent

  def siblingNativeJar(platform: String): Maybe[Path] =
    siblingFile(AssetResolver.nativeJarFileName(GateVersion.version, platform))

  def siblingManifest(): Maybe[Path] =
    siblingFile(AssetResolver.manifestFileName)

  def explicitNativeJar(): Maybe[Path] =
    Option(System.getenv(AssetResolver.nativeAssetEnvironmentVariable)).filter(_.trim.nonEmpty) match
      case Some(value) => Maybe.Present(Paths.get(value.trim))
      case None => Maybe.Absent

  def embeddedAssetAvailable(platform: String): Boolean =
    val loader = getClass.getClassLoader
    Try(if loader == null then null else loader.getResource(s"native/$platform/${engineBinaryName(platform)}")) match
      case scala.util.Success(url) => url != null
      case scala.util.Failure(_) => false

  def lastGoodCacheVerified(platform: String, expected: String): Boolean =
    val target = platformDir(platform).resolve(engineBinaryName(platform))
    Files.isRegularFile(target) && Try(sha256Hex(target)).toOption.contains(expected)

  enum ManifestVerification derives CanEqual:
    case Verified(digest: Maybe[String])
    case Failed(error: EngineError)

  private def verifySiblingManifest(
      platform: String,
      binaryExpected: String,
      nativeJarExpected: Maybe[String],
  ): ManifestVerification =
    siblingManifest() match
      case Maybe.Absent => ManifestVerification.Verified(Maybe.Absent)
      case Maybe.Present(path) =>
        Try(Files.readString(path)) match
          case scala.util.Failure(error) =>
            ManifestVerification.Failed(
              EngineError.ManifestMismatch(s"cannot read $path: ${String.valueOf(error.getMessage)}"),
            )
          case scala.util.Success(text) =>
            ReleaseManifest.parse(text) match
              case ReleaseManifest.ParsedManifest.Malformed(reason) =>
                ManifestVerification.Failed(EngineError.ManifestMismatch(s"$reason in $path"))
              case ReleaseManifest.ParsedManifest.Parsed(manifest, recordedDigest) =>
                verifyManifestFields(path, platform, binaryExpected, nativeJarExpected, manifest, recordedDigest)

  private def verifyManifestFields(
      path: Path,
      platform: String,
      binaryExpected: String,
      nativeJarExpected: Maybe[String],
      manifest: ReleaseManifest,
      recordedDigest: String,
  ): ManifestVerification =
    def failed(reason: String): ManifestVerification =
      ManifestVerification.Failed(EngineError.ManifestMismatch(s"$reason in $path"))
    if !ReleaseManifest.verifyDigest(manifest, recordedDigest) then
      failed(s"recorded digest $recordedDigest does not match the canonical manifest digest")
    else if manifest.gateVersion != GateVersion.version then
      failed(s"gateVersion ${manifest.gateVersion} != ${GateVersion.version} in this artifact")
    else if manifest.corpusHash != RuleCorpus.hash then
      failed(s"corpusHash ${manifest.corpusHash} != packaged corpus hash ${RuleCorpus.hash}")
    else
      mainJarPath() match
        case Maybe.Present(jar) if !Try(sha256Hex(jar)).toOption.contains(manifest.mainJarSha256) =>
          failed(s"mainJarSha256 ${manifest.mainJarSha256} does not match this main jar $jar")
        case _ =>
          nativeJarExpected match
            case Maybe.Present(expectedNative) if !manifest.nativeSha256ByPlatform.get(platform).contains(expectedNative) =>
              failed(s"native sha256 for $platform in the manifest does not match the embedded native-jar checksum")
            case _ if !manifest.embeddedEngineHashes.get(s"ast-grep-$platform").contains(binaryExpected) =>
              failed(s"engine hash ast-grep-$platform in the manifest does not match the embedded binary checksum")
            case _ => ManifestVerification.Verified(Maybe.Present(recordedDigest))

  enum ArchiveVerification derives CanEqual:
    case Verified
    case Failed(error: EngineError)

  private def verifySelectedArchive(archive: Path, nativeJarExpected: Maybe[String]): ArchiveVerification =
    if !Files.isRegularFile(archive) then
      ArchiveVerification.Failed(
        EngineError.NativeSelectionFailed(
          s"fbr-gates: selected native archive does not exist: $archive (selected explicitly or as the sibling native jar); engine unavailable",
        ),
      )
    else
      Try(sha256Hex(archive)) match
        case scala.util.Failure(error) =>
          ArchiveVerification.Failed(
            EngineError.NativeSelectionFailed(
              s"fbr-gates: cannot read selected native archive $archive: ${String.valueOf(error.getMessage)}; engine unavailable",
            ),
          )
        case scala.util.Success(actual) =>
          AssetResolver.verifyNativeJarSha(nativeJarExpected, actual) match
            case NativeJarCheck.Verified(_) | NativeJarCheck.NoExpectedChecksum(_) => ArchiveVerification.Verified
            case NativeJarCheck.Mismatch(expected, actualSha) =>
              ArchiveVerification.Failed(
                EngineError.NativeJarChecksumMismatch(archive.toString, expected, actualSha),
              )

  def ensureEngine(platform: String): Either[EngineError, ExtractedEngine] =
    if !Platform.isSupported(platform) then Left(EngineError.UnsupportedPlatform(platform))
    else
      expectedSha256(platform) match
        case None => Left(EngineError.MissingEmbeddedAsset(platform))
        case Some(expected) =>
          val nativeJarExpected = nativeJarExpectedSha256(platform)
          verifySiblingManifest(platform, expected, nativeJarExpected) match
            case ManifestVerification.Failed(error) => Left(error)
            case ManifestVerification.Verified(manifestDigest) =>
              val selection = AssetResolver.select(
                platform = platform,
                explicitJar = explicitNativeJar(),
                siblingJar = siblingNativeJar(platform),
                embeddedAvailable = embeddedAssetAvailable(platform),
                lastGoodCacheVerified = lastGoodCacheVerified(platform, expected),
                manifestDigest = manifestDigest,
              )
              selection match
                case AssetSelection.Unavailable(reason) =>
                  Left(EngineError.NativeSelectionFailed(reason))
                case AssetSelection.Selected(_, archive) =>
                  verifySelectedArchive(archive, nativeJarExpected) match
                    case ArchiveVerification.Failed(error) => Left(error)
                    case ArchiveVerification.Verified =>
                      val sourceDescription = manifestDigest match
                        case Maybe.Present(digest) => s"native archive $archive (sha256 ok, release manifest digest $digest)"
                        case Maybe.Absent => s"native archive $archive (sha256 ok)"
                      withExtractionLock {
                        finishLocked(
                          platform,
                          expected,
                          sourceDescription,
                          extractEngineFromNativeJarLocked(archive, platform, expected),
                        )
                      }
                case AssetSelection.Embedded(_) =>
                  withExtractionLock {
                    finishLocked(
                      platform,
                      expected,
                      s"embedded native asset for $platform (sha256 ok)",
                      extractEngineLocked(platform, expected),
                    )
                  }
                case AssetSelection.LastGoodCache(_) =>
                  withExtractionLock {
                    finishLocked(
                      platform,
                      expected,
                      s"verified last-good cache for $platform (sha256 ok)",
                      verifiedCacheEngineLocked(platform, expected),
                    )
                  }

  private def finishLocked(
      platform: String,
      expected: String,
      sourceDescription: String,
      engineResult: Either[EngineError, Path],
  ): Either[EngineError, ExtractedEngine] =
    val rulesResult = engineResult.flatMap(_ => extractRulesLocked())
    rulesResult.map { rules =>
      ExtractedEngine(
        enginePath = platformDir(platform).resolve(engineBinaryName(platform)),
        rulesDir = rules.rulesDir,
        configPath = rules.configPath,
        platform = platform,
        corpusHash = rules.corpusHash,
        expectedSha256 = expected,
        nativeSource = sourceDescription,
      )
    }

  private def verifiedCacheEngineLocked(platform: String, expected: String): Either[EngineError, Path] =
    val target = platformDir(platform).resolve(engineBinaryName(platform))
    if Files.isRegularFile(target) && Try(sha256Hex(target)).toOption.contains(expected) then Right(target)
    else
      Left(
        EngineError.NativeSelectionFailed(
          s"fbr-gates: no verified last-good engine for platform $platform at $target; supported matrix: ${Platform.supportedMatrix.mkString(", ")}; engine unavailable",
        ),
      )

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
    val target = directory.resolve(engineBinaryName(platform))
    val ensured = Try(Files.createDirectories(directory)).toOption
    ensured match
      case None => Left(EngineError.ExtractionFailed(s"cannot create cache directory $directory"))
      case Some(_) if Files.exists(target) =>
        val actual = sha256Hex(target)
        if actual == expected then Right(target)
        else Left(EngineError.ChecksumMismatch(target.toString, expected, actual))
      case Some(_) =>
        RuleCorpus.readResource(s"native/$platform/${engineBinaryName(platform)}") match
          case None => Left(EngineError.MissingEmbeddedAsset(platform))
          case Some(bytes) =>
            val temp = directory.resolve(s".${engineBinaryName(platform)}.${ProcessHandle.current().pid()}.tmp")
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

  enum NativeJarRead derives CanEqual:
    case Read(engineBytes: Array[Byte], licenseBytes: Maybe[Array[Byte]])
    case Failed(error: EngineError)

  private def readNativeJarEntries(archive: Path, platform: String): NativeJarRead =
    var engineBytes: Array[Byte] = null
    var license: Maybe[Array[Byte]] = Maybe.Absent
    var failure: String = null
    Try(new ZipFile(archive.toFile)) match
      case scala.util.Failure(error) =>
        NativeJarRead.Failed(
          EngineError.NativeSelectionFailed(
            s"fbr-gates: cannot open selected native archive $archive: ${String.valueOf(error.getMessage)}; engine unavailable",
          ),
        )
      case scala.util.Success(zip) =>
        try
          val entryName = s"native/$platform/${engineBinaryName(platform)}"
          val entry = zip.getEntry(entryName)
          if entry == null then failure = s"native archive $archive has no entry $entryName for platform $platform"
          else
            val stream = zip.getInputStream(entry)
            try engineBytes = stream.readAllBytes()
            finally stream.close()
            val licenseEntry = zip.getEntry(s"native/$platform/$licenseFileName")
            if licenseEntry != null then
              val licenseStream = zip.getInputStream(licenseEntry)
              try license = Maybe.Present(licenseStream.readAllBytes())
              finally licenseStream.close()
        catch
          case error: Exception =>
            failure = s"cannot read selected native archive $archive: ${String.valueOf(error.getMessage)}"
        finally zip.close()
        if failure != null then
          NativeJarRead.Failed(EngineError.NativeSelectionFailed(s"fbr-gates: $failure; engine unavailable"))
        else NativeJarRead.Read(engineBytes, license)

  private def extractEngineFromNativeJarLocked(
      archive: Path,
      platform: String,
      expected: String,
  ): Either[EngineError, Path] =
    val directory = platformDir(platform)
    val target = directory.resolve(engineBinaryName(platform))
    val ensured = Try(Files.createDirectories(directory)).toOption
    ensured match
      case None => Left(EngineError.ExtractionFailed(s"cannot create cache directory $directory"))
      case Some(_) if Files.exists(target) =>
        val actual = sha256Hex(target)
        if actual == expected then Right(target)
        else Left(EngineError.ChecksumMismatch(target.toString, expected, actual))
      case Some(_) =>
        readNativeJarEntries(archive, platform) match
          case NativeJarRead.Failed(error) => Left(error)
          case NativeJarRead.Read(bytes, licenseBytes) =>
            val actual = RuleCorpus.sha256Hex(bytes)
            if actual != expected then
              Left(
                EngineError.NativeSelectionFailed(
                  s"fbr-gates: native archive $archive entry native/$platform/${engineBinaryName(platform)} checksum mismatch (expected sha256 $expected, actual sha256 $actual); refusing to run; the previously verified cache is untouched",
                ),
              )
            else
              val temp = directory.resolve(s".${engineBinaryName(platform)}.${ProcessHandle.current().pid()}.tmp")
              val written = Try(Files.write(temp, bytes)).toOption
              written match
                case None =>
                  val _ = Try(Files.deleteIfExists(temp))
                  Left(EngineError.ExtractionFailed(s"cannot write temporary engine file $temp"))
                case Some(_) =>
                  makeExecutable(temp)
                  moveAtomically(temp, target, replaceExisting = false, expectedSha256 = Some(expected)) match
                    case Right(_) =>
                      licenseBytes match
                        case Maybe.Present(licenseData) =>
                          val _ = writeAtomically(directory.resolve(licenseFileName), licenseData)
                        case Maybe.Absent => ()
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
