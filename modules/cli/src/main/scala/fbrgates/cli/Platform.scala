package fbrgates.cli

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Try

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

  private def directoryNames(directory: String): List[String] =
    Try(Files.list(Paths.get(directory))).toOption match
      case Some(stream) =>
        try stream.iterator().asScala.map(_.getFileName.toString).toList
        finally stream.close()
      case None => Nil

  def detectMusl(): Boolean =
    val libraryNames = directoryNames("/lib") ++ directoryNames("/usr/lib")
    val osRelease = Try(Files.readString(Paths.get("/etc/os-release"))).toOption.toList
    isMuslEnvironment(libraryNames ++ osRelease)

  def current: String =
    platformId(
      osName = System.getProperty("os.name"),
      osArch = System.getProperty("os.arch"),
      isMuslDetected = detectMusl(),
    )

  def unsupportedDiagnostic(platform: String): String =
    val muslNote =
      if platform.endsWith("-musl") then " (musl system detected; no musl asset is embedded)" else ""
    s"fbr-gates: unsupported platform $platform$muslNote; supported matrix: ${supportedMatrix.mkString(", ")}; engine unavailable"
