package fbrgates.cli
import fbrgates.rules.RuleCorpus
import kyo.*

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.nio.file.attribute.PosixFilePermissions
import java.util.zip.ZipFile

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
end EngineError

final case class RulesExtraction(rulesDir: Path, configPath: Path, corpusHash: String)

final case class ExtractedEngine(
    enginePath: Path,
    rulesDir: Path,
    configPath: Path,
    platform: String,
    corpusHash: String,
    expectedSha256: String,
    nativeSource: String
)

object EmbeddedEngine:

  val checksumsResource: String = "native/checksums.properties"
  val engineFileName: String    = "ast-grep"
  val licenseFileName: String   = "LICENSE"
  val lockFileName: String      = ".extraction.lock"
  val corpusHashMarker: String  = ".corpus-hash"

  def cacheRoot(environmentHome: Maybe[String], userHome: String): Path =
    environmentHome
      .filter(_.trim.nonEmpty)
      .fold(Path(userHome) / ".cache" / "fbr-gates")(home => Path(home.trim))

  def cacheRoot()(using kyo.Frame): Path < Sync =
    for
      envHome <- kyo.System.env[String]("FBR_GATES_HOME")
      root <-
        envHome
          .filter(_.trim.nonEmpty)
          .fold(
            for userHome <- kyo.System.property[String]("user.home") yield cacheRoot(Absent, userHome.getOrElse(""))
          )(home => Sync.defer(Path(home.trim)))
    yield root

  def versionDir()(using kyo.Frame): Path < Sync =
    cacheRoot().map(_ / GateVersion.version)

  def platformDir(platform: String)(using kyo.Frame): Path < Sync =
    versionDir().map(_ / platform)

  def rulesDir()(using kyo.Frame): Path < Sync =
    versionDir().map(_ / "rules")

  private def guard[A](op: A < PathWrite)(onFail: FileSystemException => EngineError)(using
      kyo.Frame
  ): A < (PathWrite & Sync & Abort[EngineError]) =
    Abort.run[FileSystemException](Path.run(op)).flatMap {
      case Result.Success(a) => a
      case Result.Failure(e) => Abort.fail(onFail(e))
      case Result.Panic(t)   => Abort.panic(t)
    }

  private def ignoreFailures(op: Unit < PathWrite)(using kyo.Frame): Unit < (PathWrite & Sync) =
    Abort.run[FileSystemException](op).map(_ => ())

  private def allExist(checks: List[Boolean < PathRead])(using kyo.Frame): Boolean < PathRead =
    val start: Boolean < PathRead = true
    checks.foldLeft(start) { (acc, check) =>
      acc.flatMap { ok =>
        if ok then check else false
      }
    }

  private def toJava(path: Path): java.nio.file.Path = Paths.get(path.toString)

  def parseChecksums(text: String): Map[String, String] =
    text.linesIterator
      .map(_.trim)
      .filter(line => line.nonEmpty && !line.startsWith("#"))
      .flatMap { line =>
        val separator = line.indexOf('=')
        if separator > 0 then Present(line.substring(0, separator).trim -> line.substring(separator + 1).trim)
        else Absent
      }
      .toMap

  def expectedSha256(platform: String): Maybe[String] =
    RuleCorpus.readResource(checksumsResource).flatMap { bytes =>
      Maybe.fromOption(parseChecksums(new String(bytes, StandardCharsets.UTF_8)).get(platform))
    }

  def engineBinaryName(platform: String): String =
    if platform.startsWith("windows-") then "ast-grep.exe" else "ast-grep"

  def embeddedChecksums(): Map[String, String] =
    RuleCorpus.readResource(checksumsResource) match
      case Present(bytes) => parseChecksums(new String(bytes, StandardCharsets.UTF_8))
      case Absent         => Map.empty

  def nativeJarExpectedSha256(platform: String): Maybe[String] =
    Maybe.fromOption(embeddedChecksums().get(s"native-jar:$platform"))

  def mainJarPath(): Maybe[Path] =
    Result.catching[Throwable](Paths.get(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)) match
      case Result.Success(path) if path.toString.endsWith(".jar") && toJavaAvailable(path) =>
        Present(Path(path.toString))
      case _ => Absent

  private def toJavaAvailable(path: java.nio.file.Path): Boolean =
    java.nio.file.Files.isRegularFile(path)

  private def siblingFile(fileName: String): Maybe[Path] =
    mainJarPath().flatMap { jar =>
      val candidate = toJava(jar).getParent.resolve(fileName)
      if java.nio.file.Files.isRegularFile(candidate) then Present(Path(candidate.toString)) else Absent
    }

  def siblingNativeJar(platform: String): Maybe[Path] =
    siblingFile(AssetResolver.nativeJarFileName(GateVersion.version, platform))

  def siblingManifest(): Maybe[Path] =
    siblingFile(AssetResolver.manifestFileName)

  def explicitNativeJar()(using kyo.Frame): Maybe[Path] < Sync =
    kyo.System.env[String](AssetResolver.nativeAssetEnvironmentVariable).map { value =>
      value.filter(_.trim.nonEmpty).map(v => Path(v.trim))
    }

  def embeddedAssetAvailable(platform: String): Boolean =
    val loader = getClass.getClassLoader
    val available =
      if loader == null then false else loader.getResource(s"native/$platform/${engineBinaryName(platform)}") != null
    Result.catching[Throwable](available).toMaybe.contains(true)

  def lastGoodCacheVerified(platform: String, expected: String)(using kyo.Frame): Boolean < Sync =
    for
      directory <- platformDir(platform)
      target = directory / engineBinaryName(platform)
      regular <-
        Abort.run[FileSystemException](Path.runReadOnly(target.isRegularFile)).map {
          case Result.Success(b) => b
          case Result.Failure(_) => false
          case Result.Panic(t)   => throw t
        }
      verified <-
        if regular then
          Sync.defer(Result.catching[Throwable](RuleCorpus.sha256Hex(toJava(target))).toMaybe.contains(expected))
        else Sync.defer(false)
    yield verified

  enum ManifestVerification derives CanEqual:
    case Verified(digest: Maybe[String])
    case Failed(error: EngineError)

  private def verifySiblingManifest(
      platform: String,
      binaryExpected: String,
      nativeJarExpected: Maybe[String]
  )(using kyo.Frame): ManifestVerification < Sync =
    siblingManifest() match
      case Absent => ManifestVerification.Verified(Absent)
      case Present(path) =>
        Abort.run[FileSystemException](Path.runReadOnly(path.read)).flatMap {
          case Result.Success(text) =>
            ReleaseManifest.parse(text) match
              case ReleaseManifest.ParsedManifest.Malformed(reason) =>
                ManifestVerification.Failed(EngineError.ManifestMismatch(s"$reason in $path"))
              case ReleaseManifest.ParsedManifest.Parsed(manifest, recordedDigest) =>
                verifyManifestFields(path, platform, binaryExpected, nativeJarExpected, manifest, recordedDigest)
          case Result.Failure(error) =>
            ManifestVerification.Failed(
              EngineError.ManifestMismatch(s"cannot read $path: ${String.valueOf(error.getMessage)}")
            )
          case Result.Panic(t) => Abort.panic(t)
        }

  private def verifyManifestFields(
      path: Path,
      platform: String,
      binaryExpected: String,
      nativeJarExpected: Maybe[String],
      manifest: ReleaseManifest,
      recordedDigest: String
  ): ManifestVerification < Sync =
    def failed(reason: String): ManifestVerification =
      ManifestVerification.Failed(EngineError.ManifestMismatch(s"$reason in $path"))
    if !ReleaseManifest.verifyDigest(manifest, recordedDigest) then
      Sync.defer(failed(s"recorded digest $recordedDigest does not match the canonical manifest digest"))
    else if manifest.gateVersion != GateVersion.version then
      Sync.defer(failed(s"gateVersion ${manifest.gateVersion} != ${GateVersion.version} in this artifact"))
    else if manifest.corpusHash != RuleCorpus.hash then
      Sync.defer(failed(s"corpusHash ${manifest.corpusHash} != packaged corpus hash ${RuleCorpus.hash}"))
    else
      Sync.defer(mainJarPath()).flatMap {
        case Present(jar) =>
          Sync
            .defer(
              Result.catching[Throwable](RuleCorpus.sha256Hex(toJava(jar))).toMaybe.contains(manifest.mainJarSha256)
            )
            .flatMap { jarMatches =>
              if !jarMatches then
                Sync.defer(failed(s"mainJarSha256 ${manifest.mainJarSha256} does not match this main jar $jar"))
              else
                Sync.defer(
                  verifyManifestNativeFields(
                    path,
                    platform,
                    binaryExpected,
                    nativeJarExpected,
                    manifest,
                    recordedDigest
                  )
                )
            }
        case Absent =>
          Sync.defer(
            verifyManifestNativeFields(path, platform, binaryExpected, nativeJarExpected, manifest, recordedDigest)
          )
      }
    end if
  end verifyManifestFields

  private def verifyManifestNativeFields(
      path: Path,
      platform: String,
      binaryExpected: String,
      nativeJarExpected: Maybe[String],
      manifest: ReleaseManifest,
      recordedDigest: String
  ): ManifestVerification =
    def failed(reason: String): ManifestVerification =
      ManifestVerification.Failed(EngineError.ManifestMismatch(s"$reason in $path"))
    nativeJarExpected match
      case Present(expectedNative) if !manifest.nativeSha256ByPlatform.get(platform).contains(expectedNative) =>
        failed(s"native sha256 for $platform in the manifest does not match the embedded native-jar checksum")
      case _ if !manifest.embeddedEngineHashes.get(s"ast-grep-$platform").contains(binaryExpected) =>
        failed(s"engine hash ast-grep-$platform in the manifest does not match the embedded binary checksum")
      case _ => ManifestVerification.Verified(Present(recordedDigest))

  enum ArchiveVerification derives CanEqual:
    case Verified
    case Failed(error: EngineError)

  private def verifySelectedArchive(archive: Path, nativeJarExpected: Maybe[String])(using
      kyo.Frame
  ): ArchiveVerification < Sync =
    for
      regular <-
        Abort.run[FileSystemException](Path.runReadOnly(archive.isRegularFile)).map {
          case Result.Success(b) => b
          case Result.Failure(_) => false
          case Result.Panic(t)   => throw t
        }
      result <-
        if !regular then
          Sync.defer(
            ArchiveVerification.Failed(
              EngineError.NativeSelectionFailed(
                s"fbr-gates: selected native archive does not exist: $archive (selected explicitly or as the sibling native jar); engine unavailable"
              )
            )
          )
        else
          Abort.run[FileSystemException](Sync.defer(RuleCorpus.sha256Hex(toJava(archive)))).flatMap {
            case Result.Failure(error) =>
              ArchiveVerification.Failed(
                EngineError.NativeSelectionFailed(
                  s"fbr-gates: cannot read selected native archive $archive: ${String.valueOf(error.getMessage)}; engine unavailable"
                )
              )
            case Result.Success(actual) =>
              AssetResolver.verifyNativeJarSha(nativeJarExpected, actual) match
                case NativeJarCheck.Verified(_) | NativeJarCheck.NoExpectedChecksum(_) => ArchiveVerification.Verified
                case NativeJarCheck.Mismatch(expected, actualSha) =>
                  ArchiveVerification.Failed(
                    EngineError.NativeJarChecksumMismatch(archive.toString, expected, actualSha)
                  )
            case Result.Panic(t) => Abort.panic(t)
          }
    yield result

  def ensureEngine(platform: String)(using kyo.Frame): Result[EngineError, ExtractedEngine] < Sync =
    discharge(ensureEngineEffect(platform))

  private def ensureEngineEffect(
      platform: String
  )(using kyo.Frame): ExtractedEngine < (PathWrite & Sync & Async & Abort[EngineError]) =
    if !Platform.isSupported(platform) then Abort.fail(EngineError.UnsupportedPlatform(platform))
    else
      expectedSha256(platform) match
        case Absent => Abort.fail(EngineError.MissingEmbeddedAsset(platform))
        case Present(expected) =>
          val nativeJarExpected = nativeJarExpectedSha256(platform)
          verifySiblingManifest(platform, expected, nativeJarExpected).flatMap {
            case ManifestVerification.Failed(error) => Abort.fail(error)
            case ManifestVerification.Verified(manifestDigest) =>
              for
                explicitJar <- explicitNativeJar()
                lastGood    <- lastGoodCacheVerified(platform, expected)
                selection = AssetResolver.select(
                  platform = platform,
                  explicitJar = explicitJar,
                  siblingJar = siblingNativeJar(platform),
                  embeddedAvailable = embeddedAssetAvailable(platform),
                  lastGoodCacheVerified = lastGood,
                  manifestDigest = manifestDigest
                )
                result <- selection match
                  case AssetSelection.Unavailable(reason) =>
                    Abort.fail(EngineError.NativeSelectionFailed(reason))
                  case AssetSelection.Selected(_, archive) =>
                    verifySelectedArchive(archive, nativeJarExpected).flatMap {
                      case ArchiveVerification.Failed(error) => Abort.fail(error)
                      case ArchiveVerification.Verified =>
                        val sourceDescription = manifestDigest match
                          case Present(digest) =>
                            s"native archive $archive (sha256 ok, release manifest digest $digest)"
                          case Absent => s"native archive $archive (sha256 ok)"
                        withExtractionLock {
                          finishLocked(
                            platform,
                            expected,
                            sourceDescription,
                            extractEngineFromNativeJarLocked(archive, platform, expected)
                          )
                        }
                    }
                  case AssetSelection.Embedded(_) =>
                    withExtractionLock {
                      finishLocked(
                        platform,
                        expected,
                        s"embedded native asset for $platform (sha256 ok)",
                        extractEngineLocked(platform, expected)
                      )
                    }
                  case AssetSelection.LastGoodCache(_) =>
                    withExtractionLock {
                      finishLocked(
                        platform,
                        expected,
                        s"verified last-good cache for $platform (sha256 ok)",
                        verifiedCacheEngineLocked(platform, expected)
                      )
                    }
              yield result
          }

  private def finishLocked(
      platform: String,
      expected: String,
      sourceDescription: String,
      engineEffect: Path < (PathWrite & Sync & Abort[EngineError])
  )(using kyo.Frame): ExtractedEngine < (PathWrite & Sync & Abort[EngineError]) =
    for
      _         <- engineEffect
      rules     <- extractRulesLocked()
      directory <- platformDir(platform)
    yield ExtractedEngine(
      enginePath = directory / engineBinaryName(platform),
      rulesDir = rules.rulesDir,
      configPath = rules.configPath,
      platform = platform,
      corpusHash = rules.corpusHash,
      expectedSha256 = expected,
      nativeSource = sourceDescription
    )

  private def verifiedCacheEngineLocked(platform: String, expected: String)(using
      kyo.Frame
  ): Path < (PathWrite & Sync & Abort[EngineError]) =
    for
      directory <- platformDir(platform)
      target = directory / engineBinaryName(platform)
      regular <- target.isRegularFile
      verified <-
        if regular then
          Sync.defer(Result.catching[Throwable](RuleCorpus.sha256Hex(toJava(target))).toMaybe.contains(expected))
        else Sync.defer(false)
      result <-
        if verified then Sync.defer(target)
        else
          Abort.fail(
            EngineError.NativeSelectionFailed(
              s"fbr-gates: no verified last-good engine for platform $platform at $target; supported matrix: ${Platform.supportedMatrix.mkString(", ")}; engine unavailable"
            )
          )
    yield result

  def ensureRules()(using kyo.Frame): Result[EngineError, RulesExtraction] < Sync =
    discharge(withExtractionLock(extractRulesLocked()))

  def testCorpusPaths(): List[String] =
    val declarations = RuleCorpus.listResourceDir("test").filter(_.endsWith(".yml")).map(name => s"test/$name")
    val snapshots =
      RuleCorpus
        .listResourceDir("test/__snapshots__")
        .filter(_.endsWith(".yml"))
        .map(name => s"test/__snapshots__/$name")
    (declarations ++ snapshots).sorted

  def ensureTestCorpus()(using kyo.Frame): Result[EngineError, Path] < Sync =
    discharge(withExtractionLock(extractTestCorpusLocked()))

  private def extractTestCorpusLocked()(using kyo.Frame): Path < (PathWrite & Sync & Abort[EngineError]) =
    val entries = testCorpusPaths().flatMap(path => RuleCorpus.readResource(path).map(bytes => (path, bytes)))
    if entries.isEmpty then Abort.fail(EngineError.MissingResource("test"))
    else
      val hash      = RuleCorpus.computeHash(entries)
      val directory = rulesDir()
      for
        dir <- directory
        marker = dir / ".test-corpus-hash"
        markerPresent <- marker.exists
        markerMatches <-
          if markerPresent then
            Abort.run[FileSystemException](marker.read).map {
              case Result.Success(text) => text.trim == hash
              case Result.Failure(_)    => false
              case Result.Panic(t)      => throw t
            }
          else Sync.defer(false)
        allPresent <- allExist(entries.map { case (relativePath, _) => (dir / relativePath).exists })
        result <-
          if markerMatches && allPresent then Sync.defer(dir)
          else
            for
              _ <- guard(dir.mkDir)(_ => EngineError.ExtractionFailed(s"cannot create rules directory $dir"))
              failures <- entries
                .map { case (relativePath, bytes) =>
                  Abort.run[EngineError](writeAtomically(dir / relativePath, Span.from(bytes))).map {
                    case Result.Success(_) => Absent
                    case Result.Failure(e) => Present(e)
                    case Result.Panic(t)   => throw t
                  }
                }
                .foldLeft((Sync.defer(List.empty[EngineError]): List[EngineError] < (PathWrite & Sync))) {
                  (acc, attempt) =>
                    acc.flatMap(failuresSoFar => attempt.map(maybeError => failuresSoFar ++ maybeError.toChunk))
                }
              _ <-
                Maybe.fromOption(failures.headOption) match
                  case Present(error) => Abort.fail(error)
                  case Absent =>
                    pruneStaleCorpusFiles(dir, corpusKeepPaths(RuleCorpus.corpusEntries))
                      .flatMap(_ => writeAtomically(marker, Span.from((hash + "\n").getBytes(StandardCharsets.UTF_8))))
            yield dir
      yield result
      end for
    end if
  end extractTestCorpusLocked

  def extractedCorpusHash(rulesDir: Path)(using kyo.Frame): Maybe[String] < Sync =
    val entries = RuleCorpus.corpusFiles.map { relativePath =>
      val file = rulesDir / relativePath
      Abort.run[FileSystemException](Path.runReadOnly(file.readBytes)).map {
        case Result.Success(bytes) => Present((relativePath, bytes.toArray))
        case Result.Failure(_)     => Absent
        case Result.Panic(t)       => throw t
      }
    }
    entries
      .foldLeft(Sync.defer(List.empty[(String, Array[Byte])])) { (acc, attempt) =>
        acc.flatMap(collected => attempt.map(maybeEntry => collected ++ maybeEntry.toChunk))
      }
      .map { entries =>
        if entries.size == RuleCorpus.corpusFiles.size then Present(RuleCorpus.computeHash(entries)) else Absent
      }

  private final class EngineAbort(val error: EngineError) extends RuntimeException(error.diagnostic)

  private def discharge[A](effect: A < (PathWrite & Sync & kyo.Async & Abort[EngineError]))(using
      kyo.Frame
  ): Result[EngineError, A] < Sync =
    Sync.defer {
      import kyo.AllowUnsafe.embrace.danger
      val widened: A < (kyo.Async & Scope & Abort[Any]) =
        Abort.run[EngineError](Path.run(effect)).flatMap {
          case Result.Success(a) => a
          case Result.Failure(e) => Abort.fail(new EngineAbort(e): Any)
          case Result.Panic(t)   => Abort.panic(t)
        }
      kyo.KyoApp.Unsafe.runAndBlock(kyo.Duration.Infinity)(widened) match
        case Result.Success(a)              => Result.succeed(a)
        case Result.Failure(t: EngineAbort) => Result.fail(t.error)
        case Result.Failure(t)              => throw t
        case Result.Panic(t)                => throw t
    }

  private def withExtractionLock[A](body: => A < (PathWrite & Sync & Abort[EngineError]))(using
      kyo.Frame
  ): A < (PathWrite & Sync & kyo.Async & Abort[EngineError]) =
    Scope.run {
      for
        dir <- versionDir()
        _   <- guard(dir.mkDir)(e => EngineError.ExtractionFailed(String.valueOf(e.getMessage)))
        lockResult <- Abort.run[FileSystemException](
          Path.runReadOnly(dir.lock(Path.LockMode.Exclusive, Path.LockWait.UntilAvailable, lockFileName))
        )
        _ <- lockResult match
          case Result.Success(_) => Sync.defer(())
          case Result.Failure(e) => Abort.fail(EngineError.ExtractionFailed(String.valueOf(e.getMessage)))
          case Result.Panic(t)   => Abort.panic(t)
        result <- body
      yield result
    }

  private def extractEngineLocked(platform: String, expected: String)(using
      kyo.Frame
  ): Path < (PathWrite & Sync & Abort[EngineError]) =
    for
      directory <- platformDir(platform)
      target = directory / engineBinaryName(platform)
      _        <- guard(directory.mkDir)(_ => EngineError.ExtractionFailed(s"cannot create cache directory $directory"))
      existing <- target.exists
      result <-
        if existing then
          for
            actual <- sha256HexOf(target)
            checked <-
              if actual == expected then Sync.defer(target)
              else Abort.fail(EngineError.ChecksumMismatch(target.toString, expected, actual))
          yield checked
        else
          RuleCorpus.readResource(s"native/$platform/${engineBinaryName(platform)}") match
            case Absent => Abort.fail(EngineError.MissingEmbeddedAsset(platform))
            case Present(bytes) =>
              val temp = directory / s".${engineBinaryName(platform)}.${ProcessHandle.current().pid()}.tmp"
              writeThenMove(
                temp,
                target,
                Span.from(bytes),
                expected,
                directory,
                RuleCorpus.readResource(s"native/$platform/$licenseFileName").map(Span.from)
              )
    yield result

  private def sha256HexOf(path: Path): String < Sync =
    Sync.defer(RuleCorpus.sha256Hex(toJava(path)))

  private def writeThenMove(
      temp: Path,
      target: Path,
      bytes: Span[Byte],
      expected: String,
      directory: Path,
      licenseBytes: Maybe[Span[Byte]]
  )(using kyo.Frame): Path < (PathWrite & Sync & Abort[EngineError]) =
    for
      _ <- guard(temp.writeBytes(bytes))(_ => EngineError.ExtractionFailed(s"cannot write temporary engine file $temp"))
      actual <- sha256HexOf(temp)
      result <-
        if actual != expected then
          (ignoreFailures(temp.remove).flatMap(_ =>
            Abort.fail(EngineError.ChecksumMismatch(temp.toString, expected, actual))
          ): Path < (PathWrite & Sync & Abort[EngineError]))
        else
          for
            _ <- Sync.defer(makeExecutable(temp))
            moveResult <- Abort.run[EngineError](
              moveAtomically(temp, target, replaceExisting = false, expectedSha256 = Present(expected))
            )
            _ <- moveResult match
              case Result.Success(u) =>
                for _ <- licenseWrite(directory, licenseBytes)
                yield u
              case Result.Failure(error) =>
                for
                  _      <- ignoreFailures(temp.remove)
                  failed <- Abort.fail(error)
                yield failed
              case Result.Panic(t) => Abort.panic(t)
          yield target
    yield result

  private def licenseWrite(directory: Path, licenseBytes: Maybe[Span[Byte]])(using
      kyo.Frame
  ): Unit < (PathWrite & Sync) =
    licenseBytes.fold((Sync.defer(()): Unit < (PathWrite & Sync)))(bytes =>
      Abort.run[EngineError](writeAtomically(directory / licenseFileName, bytes)).map(_ => ())
    )

  enum NativeJarRead derives CanEqual:
    case Read(engineBytes: Array[Byte], licenseBytes: Maybe[Array[Byte]])
    case Failed(error: EngineError)

  private def readNativeJarEntries(archive: Path, platform: String)(using kyo.Frame): NativeJarRead < Sync =
    Sync.defer {
      var engineBytes: Array[Byte]    = null
      var license: Maybe[Array[Byte]] = Absent
      var failure: String             = null
      Result.catching[Throwable](new ZipFile(toJava(archive).toFile)) match
        case Result.Failure(error) =>
          NativeJarRead.Failed(
            EngineError.NativeSelectionFailed(
              s"fbr-gates: cannot open selected native archive $archive: ${String.valueOf(error.getMessage)}; engine unavailable"
            )
          )
        case Result.Success(zip) =>
          try
            val entryName = s"native/$platform/${engineBinaryName(platform)}"
            val entry     = zip.getEntry(entryName)
            if entry == null then failure = s"native archive $archive has no entry $entryName for platform $platform"
            else
              val stream = zip.getInputStream(entry)
              try engineBytes = stream.readAllBytes()
              finally stream.close()
              val licenseEntry = zip.getEntry(s"native/$platform/$licenseFileName")
              if licenseEntry != null then
                val licenseStream = zip.getInputStream(licenseEntry)
                try license = Present(licenseStream.readAllBytes())
                finally licenseStream.close()
          catch
            case error: Exception =>
              failure = s"cannot read selected native archive $archive: ${String.valueOf(error.getMessage)}"
          finally zip.close()
          if failure != null then
            NativeJarRead.Failed(EngineError.NativeSelectionFailed(s"fbr-gates: $failure; engine unavailable"))
          else NativeJarRead.Read(engineBytes, license)
        case Result.Panic(t) => throw t
      end match
    }

  private def extractEngineFromNativeJarLocked(
      archive: Path,
      platform: String,
      expected: String
  )(using kyo.Frame): Path < (PathWrite & Sync & Abort[EngineError]) =
    for
      directory <- platformDir(platform)
      target = directory / engineBinaryName(platform)
      _        <- guard(directory.mkDir)(_ => EngineError.ExtractionFailed(s"cannot create cache directory $directory"))
      existing <- target.exists
      result <-
        if existing then
          for
            actual <- sha256HexOf(target)
            checked <-
              if actual == expected then Sync.defer(target)
              else Abort.fail(EngineError.ChecksumMismatch(target.toString, expected, actual))
          yield checked
        else
          readNativeJarEntries(archive, platform).flatMap {
            case NativeJarRead.Failed(error) => Abort.fail(error)
            case NativeJarRead.Read(bytes, licenseBytes) =>
              Sync.defer(RuleCorpus.sha256Hex(bytes)).flatMap { actual =>
                if actual != expected then
                  Abort.fail(
                    EngineError.NativeSelectionFailed(
                      s"fbr-gates: native archive $archive entry native/$platform/${engineBinaryName(platform)} checksum mismatch (expected sha256 $expected, actual sha256 $actual); refusing to run; the previously verified cache is untouched"
                    )
                  )
                else
                  val temp = directory / s".${engineBinaryName(platform)}.${ProcessHandle.current().pid()}.tmp"
                  writeThenMove(temp, target, Span.from(bytes), expected, directory, licenseBytes.map(Span.from))
              }
          }
    yield result

  def staleCorpusPaths(existing: List[String], keep: Set[String]): List[String] =
    existing.filterNot(keep.contains)

  private def corpusKeepPaths(entries: List[(String, Array[Byte])]): Set[String] =
    entries.map(_._1).toSet ++ testCorpusPaths().toSet ++ Set(corpusHashMarker, ".test-corpus-hash")

  private def deleteStaleCorpusFiles(directory: Path, keep: Set[String]): Boolean =
    try
      val root   = toJava(directory)
      val stream = java.nio.file.Files.walk(root)
      try
        val existing = scala.jdk.CollectionConverters
          .IteratorHasAsScala(stream.iterator())
          .asScala
          .toList
          .filter(p => java.nio.file.Files.isRegularFile(p))
          .map(p => root.relativize(p).toString.replace('\\', '/'))
        staleCorpusPaths(existing, keep).forall(rel => java.nio.file.Files.deleteIfExists(root.resolve(rel)))
      finally stream.close()
    catch case _: Throwable => false
  end deleteStaleCorpusFiles

  private def pruneStaleCorpusFiles(directory: Path, keep: Set[String])(using
      kyo.Frame
  ): Unit < (PathWrite & Sync & Abort[EngineError]) =
    Sync.defer(deleteStaleCorpusFiles(directory, keep)).flatMap { ok =>
      if ok then Sync.defer(())
      else Abort.fail(EngineError.ExtractionFailed(s"cannot prune stale corpus files in $directory"))
    }
  end pruneStaleCorpusFiles

  private def extractRulesLocked()(using kyo.Frame): RulesExtraction < (PathWrite & Sync & Abort[EngineError]) =
    val entries = RuleCorpus.corpusEntries
    if !entries.exists(_._1 == RuleCorpus.configResource) then
      Abort.fail(EngineError.MissingResource(RuleCorpus.configResource))
    else
      val hash = RuleCorpus.computeHash(entries)
      for
        directory <- rulesDir()
        marker     = directory / corpusHashMarker
        configPath = directory / RuleCorpus.configResource
        configPresent <- configPath.exists
        markerPresent <- marker.exists
        markerMatches <-
          if markerPresent then
            Abort.run[FileSystemException](marker.read).map {
              case Result.Success(text) => text.trim == hash
              case Result.Failure(_)    => false
              case Result.Panic(t)      => throw t
            }
          else Sync.defer(false)
        allPresent <- allExist(entries.map { case (relativePath, _) => (directory / relativePath).exists })
        result <-
          if configPresent && markerMatches && allPresent then Sync.defer(RulesExtraction(directory, configPath, hash))
          else
            for
              _ <- guard(directory.mkDir)(_ =>
                EngineError.ExtractionFailed(s"cannot create rules directory $directory")
              )
              failures <- entries
                .map { case (relativePath, bytes) =>
                  Abort.run[EngineError](writeAtomically(directory / relativePath, Span.from(bytes))).map {
                    case Result.Success(_) => Absent
                    case Result.Failure(e) => Present(e)
                    case Result.Panic(t)   => throw t
                  }
                }
                .foldLeft((Sync.defer(List.empty[EngineError]): List[EngineError] < (PathWrite & Sync))) {
                  (acc, attempt) =>
                    acc.flatMap(failuresSoFar => attempt.map(maybeError => failuresSoFar ++ maybeError.toChunk))
                }
              _ <- Maybe.fromOption(failures.headOption) match
                case Present(error) => Abort.fail(error)
                case Absent =>
                  pruneStaleCorpusFiles(directory, corpusKeepPaths(entries))
                    .flatMap(_ => writeAtomically(marker, Span.from((hash + "\n").getBytes(StandardCharsets.UTF_8))))
            yield RulesExtraction(directory, configPath, hash)
      yield result
      end for
    end if
  end extractRulesLocked

  private def writeAtomically(target: Path, bytes: Span[Byte])(using
      kyo.Frame
  ): Unit < (PathWrite & Sync & Abort[EngineError]) =
    target.parent match
      case Absent => Abort.fail(EngineError.ExtractionFailed(s"cannot create directory $target"))
      case Present(parent) =>
        val temp = parent / s".${target.name.getOrElse("")}.${ProcessHandle.current().pid()}.tmp"
        for
          _ <- guard(parent.mkDir)(_ => EngineError.ExtractionFailed(s"cannot create directory $parent"))
          _ <- guard(temp.writeBytes(bytes))(_ => EngineError.ExtractionFailed(s"cannot write temporary file $temp"))
          moveResult <- Abort.run[EngineError](
            moveAtomically(temp, target, replaceExisting = true, expectedSha256 = Absent)
          )
          _ <- moveResult match
            case Result.Success(_) => Sync.defer(())
            case Result.Failure(error) =>
              for
                _      <- ignoreFailures(temp.remove)
                failed <- Abort.fail(error)
              yield failed
            case Result.Panic(t) => Abort.panic(t)
        yield ()

  private def moveAtomically(
      source: Path,
      target: Path,
      replaceExisting: Boolean,
      expectedSha256: Maybe[String]
  )(using kyo.Frame): Unit < (PathWrite & Sync & Abort[EngineError]) =
    val moveOptions = Path.MoveOptions(
      replace = if replaceExisting then Path.Replace.Existing else Path.Replace.Never,
      atomicity = Path.Atomicity.Required
    )
    Abort.run[FileSystemException](source.move(target, moveOptions)).flatMap {
      case Result.Success(_) => ()
      case Result.Failure(_: FileAlreadyExistsException) if !replaceExisting =>
        for
          verified <- Abort.run[Any](sha256HexOf(target)).map {
            case Result.Success(actual) => expectedSha256.contains(actual)
            case _                      => false
          }
          result <-
            if verified then Sync.defer(())
            else
              Abort.fail(EngineError.ExtractionFailed(s"engine file already exists with differing checksum: $target"))
        yield result
      case Result.Failure(_: FileAtomicMoveUnsupportedException) =>
        Abort
          .run[FileSystemException](source.move(target, moveOptions.copy(atomicity = Path.Atomicity.Allowed)))
          .flatMap {
            case Result.Success(_)     => ()
            case Result.Failure(error) => Abort.fail(EngineError.ExtractionFailed(String.valueOf(error.getMessage)))
            case Result.Panic(t)       => Abort.panic(t)
          }
      case Result.Failure(error) => Abort.fail(EngineError.ExtractionFailed(String.valueOf(error.getMessage)))
      case Result.Panic(t)       => Abort.panic(t)
    }
  end moveAtomically

  private def makeExecutable(path: Path): Unit =
    val _ = Result.catching[Throwable](
      java.nio.file.Files.setPosixFilePermissions(toJava(path), PosixFilePermissions.fromString("rwxr-xr-x"))
    )
    val _ = toJava(path).toFile.setExecutable(true)
end EmbeddedEngine
