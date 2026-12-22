package fbrgates.rules

import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import java.util.jar.JarFile
import scala.jdk.CollectionConverters.*
import scala.util.Try

object RuleCorpus:

  val configResource: String = "sgconfig.yml"
  val rulesDirResource: String = "sg_rules"

  private val activeRuleSuffix: String = ".sg.yaml"

  private def classLoader: ClassLoader =
    val context = Thread.currentThread().getContextClassLoader
    if context != null then context else getClass.getClassLoader

  def readResource(path: String): Option[Array[Byte]] =
    val stream = classLoader.getResourceAsStream(path)
    if stream == null then None
    else
      try Some(stream.readAllBytes())
      finally stream.close()

  def listResourceDir(dir: String): List[String] =
    val fromUrl = classLoader.getResource(dir) match
      case url if url != null && url.getProtocol == "file" =>
        Try {
          val directory = Paths.get(url.toURI)
          val stream = Files.list(directory)
          try stream.iterator().asScala.filter(path => Files.isRegularFile(path)).map(_.getFileName.toString).toList
          finally stream.close()
        }.toOption
      case _ => None
    fromUrl.getOrElse(listJarResourceDir(dir)).sorted

  private def listJarResourceDir(dir: String): List[String] =
    val location = getClass.getProtectionDomain.getCodeSource.getLocation
    val codeSourcePath = Try(Paths.get(location.toURI)).toOption
    codeSourcePath match
      case Some(path) if Files.isRegularFile(path) && path.toString.endsWith(".jar") =>
        val jar = new JarFile(path.toFile)
        try
          val prefix = s"$dir/"
          jar.entries().asScala
            .map(_.getName)
            .filter(_.startsWith(prefix))
            .map(_.stripPrefix(prefix))
            .filter(name => name.nonEmpty && !name.contains("/"))
            .toList
            .distinct
        finally jar.close()
      case _ => Nil

  def corpusFiles: List[String] =
    (configResource :: listResourceDir(rulesDirResource).map(name => s"$rulesDirResource/$name")).sorted

  def corpusEntries: List[(String, Array[Byte])] =
    corpusFiles.flatMap(path => readResource(path).map(bytes => (path, bytes)))

  def sha256Hex(bytes: Array[Byte]): String =
    hexEncode(MessageDigest.getInstance("SHA-256").digest(bytes))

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
    hexEncode(digest.digest())

  private def hexEncode(digest: Array[Byte]): String =
    digest.map(byte => f"${byte & 0xff}%02x").mkString

  def computeHash(entries: Seq[(String, Array[Byte])]): String =
    val digest = MessageDigest.getInstance("SHA-256")
    entries.sortBy(_._1).foreach { case (path, bytes) =>
      digest.update(path.getBytes(java.nio.charset.StandardCharsets.UTF_8))
      digest.update(0.toByte)
      digest.update(bytes.length.toString.getBytes(java.nio.charset.StandardCharsets.UTF_8))
      digest.update('\n'.toByte)
      digest.update(bytes)
      digest.update(0.toByte)
    }
    hexEncode(digest.digest())

  lazy val hash: String =
    val entries = corpusEntries
    if entries.exists(_._1 == configResource) then computeHash(entries) else "none"

  lazy val activeRuleCount: Int =
    listResourceDir(rulesDirResource).count(_.endsWith(activeRuleSuffix))
