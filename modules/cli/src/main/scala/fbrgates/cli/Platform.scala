package fbrgates.cli
import kyo.*

object Platform:

  val supportedMatrix: List[String] =
    List("linux-x64-gnu", "linux-arm64-gnu", "darwin-x64", "darwin-arm64", "windows-x64")

  def osToken(osName: String): String =
    val normalized = osName.trim.toLowerCase
    if normalized.contains("linux") then "linux"
    else if normalized.contains("darwin") || normalized.contains("mac") then "darwin"
    else if normalized.contains("win") then "windows"
    else normalized

  def archToken(osArch: String): String =
    osArch.trim.toLowerCase match
      case "amd64" | "x86_64" | "x64" => "x64"
      case "aarch64" | "arm64"        => "arm64"
      case other                      => other

  def platformId(osName: String, osArch: String, isMuslDetected: Boolean): String =
    val os = osToken(osName)
    val libcSuffix =
      if os == "linux" && isMuslDetected then "-musl"
      else if os == "linux" then "-gnu"
      else ""
    s"$os-${archToken(osArch)}$libcSuffix"

  def isSupported(platform: String): Boolean = supportedMatrix.contains(platform)

  def isMuslMarker(marker: String): Boolean = marker.toLowerCase.contains("musl")

  def isMuslEnvironment(markers: Seq[String]): Boolean = markers.exists(isMuslMarker)

  private def directoryNames(directory: String)(using Frame): List[String] < Sync =
    Abort.run[FileSystemException](Path.runReadOnly(Path(directory).list)).map {
      case Result.Success(entries) => entries.toList.flatMap(_.name.toChunk)
      case Result.Failure(_)       => Nil
      case Result.Panic(t)         => throw t
    }

  def detectMusl()(using Frame): Boolean < Sync =
    for
      libraryNames <- directoryNames("/lib")
      usrLibNames  <- directoryNames("/usr/lib")
      osRelease <-
        Abort.run[FileSystemException](Path.runReadOnly(Path("/etc/os-release").read)).map {
          case Result.Success(text) => List(text)
          case Result.Failure(_)    => Nil
          case Result.Panic(t)      => throw t
        }
    yield isMuslEnvironment(libraryNames ++ usrLibNames ++ osRelease)

  def current(using Frame): String < Sync =
    for
      osName <- System.property[String]("os.name")
      osArch <- System.property[String]("os.arch")
      musl   <- detectMusl()
    yield platformId(osName.getOrElse(""), osArch.getOrElse(""), musl)

  def unsupportedDiagnostic(platform: String): String =
    val muslNote =
      if platform.endsWith("-musl") then " (musl system detected; no musl asset is embedded)" else ""
    s"fbr-gates: unsupported platform $platform$muslNote; supported matrix: ${supportedMatrix.mkString(", ")}; engine unavailable"
end Platform
