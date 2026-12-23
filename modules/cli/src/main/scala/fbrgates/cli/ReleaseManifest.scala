package fbrgates.cli

import fbrgates.rules.RuleCorpus
import kyo.{Absent, Maybe, Present}

import java.nio.charset.StandardCharsets

final case class ReleaseManifest(
    gateVersion: String,
    mainJarSha256: String,
    nativeSha256ByPlatform: Map[String, String],
    corpusHash: String,
    embeddedEngineHashes: Map[String, String]
)

object ReleaseManifest:

  def canonicalSerialization(manifest: ReleaseManifest): String =
    val lines = List(
      List(
        s"gateVersion=${manifest.gateVersion}",
        s"mainJarSha256=${manifest.mainJarSha256}",
        s"corpusHash=${manifest.corpusHash}"
      ),
      manifest.nativeSha256ByPlatform.toList.sorted.map { case (platform, sha256) =>
        s"native:$platform=$sha256"
      },
      manifest.embeddedEngineHashes.toList.sorted.map { case (name, sha256) =>
        s"engine:$name=$sha256"
      }
    ).flatten
    lines.mkString("\n")

  def digest(manifest: ReleaseManifest): String =
    val bytes = canonicalSerialization(manifest).getBytes(StandardCharsets.UTF_8)
    RuleCorpus.sha256Hex(bytes)

  def render(manifest: ReleaseManifest): String =
    canonicalSerialization(manifest) + "\ndigest=" + digest(manifest) + "\n"

  enum ParsedManifest derives CanEqual:
    case Parsed(manifest: ReleaseManifest, digest: String)
    case Malformed(reason: String)

  def parse(text: String): ParsedManifest =
    val lines      = text.split("\n").toList.filter(_.nonEmpty)
    val digestLine = if lines.nonEmpty then Present(lines.last) else Absent
    digestLine match
      case Present(digest) if digest.startsWith("digest=") =>
        val recordedDigest = digest.stripPrefix("digest=").trim
        parseCanonicalLines(lines.dropRight(1)) match
          case Maybe.Present(manifest) => ParsedManifest.Parsed(manifest, recordedDigest)
          case Maybe.Absent            => ParsedManifest.Malformed("release manifest fields are incomplete or unknown")
      case _ => ParsedManifest.Malformed("release manifest has no trailing digest line")

  private def parseCanonicalLines(lines: List[String]): Maybe[ReleaseManifest] =
    var gateVersion      = ""
    var mainJarSha256    = ""
    var corpusHash       = ""
    var nativeByPlatform = Map.empty[String, String]
    var engineHashes     = Map.empty[String, String]
    var malformed        = false
    lines.foreach { line =>
      val separator = line.indexOf('=')
      if separator <= 0 then malformed = true
      else
        val key   = line.substring(0, separator)
        val value = line.substring(separator + 1)
        if key == "gateVersion" then gateVersion = value
        else if key == "mainJarSha256" then mainJarSha256 = value
        else if key == "corpusHash" then corpusHash = value
        else if key.startsWith("native:") then
          nativeByPlatform = nativeByPlatform.updated(key.stripPrefix("native:"), value)
        else if key.startsWith("engine:") then engineHashes = engineHashes.updated(key.stripPrefix("engine:"), value)
        else malformed = true
    }
    if malformed || gateVersion.isEmpty || mainJarSha256.isEmpty || corpusHash.isEmpty then Maybe.Absent
    else
      Maybe.Present(
        ReleaseManifest(gateVersion, mainJarSha256, nativeByPlatform, corpusHash, engineHashes)
      )
  end parseCanonicalLines

  def verifyDigest(manifest: ReleaseManifest, recordedDigest: String): Boolean =
    digest(manifest) == recordedDigest
end ReleaseManifest
