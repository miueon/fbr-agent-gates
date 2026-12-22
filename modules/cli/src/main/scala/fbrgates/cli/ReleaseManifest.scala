package fbrgates.cli

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

final case class ReleaseManifest(
    gateVersion: String,
    mainJarSha256: String,
    nativeSha256ByPlatform: Map[String, String],
    corpusHash: String,
    embeddedEngineHashes: Map[String, String],
)

object ReleaseManifest:

  def canonicalSerialization(manifest: ReleaseManifest): String =
    val lines = List(
      List(
        s"gateVersion=${manifest.gateVersion}",
        s"mainJarSha256=${manifest.mainJarSha256}",
        s"corpusHash=${manifest.corpusHash}",
      ),
      manifest.nativeSha256ByPlatform.toList.sorted.map { case (platform, sha256) =>
        s"native:$platform=$sha256"
      },
      manifest.embeddedEngineHashes.toList.sorted.map { case (name, sha256) =>
        s"engine:$name=$sha256"
      },
    ).flatten
    lines.mkString("\n")

  def digest(manifest: ReleaseManifest): String =
    val bytes = canonicalSerialization(manifest).getBytes(StandardCharsets.UTF_8)
    MessageDigest
      .getInstance("SHA-256")
      .digest(bytes)
      .map(byte => f"${byte & 0xff}%02x")
      .mkString
