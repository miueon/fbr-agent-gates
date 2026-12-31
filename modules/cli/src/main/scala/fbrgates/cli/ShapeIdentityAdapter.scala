package fbrgates.cli

import fbrgates.rules.{EngineId, KeyCapability, KeyComponent, SemanticIdentity}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}

object ShapeIdentityAdapter:

  val webServiceApiRuleId = "shape-webservice-must-be-under-api-package"

  val capabilities: Map[(EngineId, String), KeyCapability] =
    Map((EngineId.AstGrep, webServiceApiRuleId) -> KeyCapability.Stable)

  def stamp(root: Path, findings: List[Finding]): List[Finding] =
    findings.map { finding =>
      if finding.rule != webServiceApiRuleId then finding
      else
        identityFor(root, finding) match
          case Present(identity) => finding.copy(semanticIdentity = Present(identity))
          case Absent            => finding
    }

  private def identityFor(root: Path, finding: Finding): Maybe[SemanticIdentity] =
    finding.span match
      case Present(span) =>
        Result
          .catching[Throwable](Files.readString(root.resolve(finding.file)))
          .toMaybe
          .flatMap(text => declaredTypeAt(text, span))
          .map { qualifiedType =>
            SemanticIdentity(
              EngineId.AstGrep,
              webServiceApiRuleId,
              moduleOf(finding.file),
              List(KeyComponent("type", qualifiedType))
            )
          }
      case Absent => Absent

  private val packagePattern             = "^\\s*package\\s+([\\w.]+)\\s*;".r
  private val webServiceInterfacePattern = "\\binterface\\s+(\\w*WebService)\\b".r

  private def declaredTypeAt(text: String, span: SourceSpan): Maybe[String] =
    val lines = text.split("\n").toSeq
    val packageName =
      lines.view.flatMap(lineText => packagePattern.findFirstMatchIn(lineText)).map(_.group(1)).headOption
    val onStartLine = lines.zipWithIndex.view
      .filter { case (_, index) => index + 1 == span.startLine }
      .flatMap { case (lineText, _) =>
        webServiceInterfacePattern.findAllMatchIn(lineText).map(m => (m.group(1), m.start + 1)).toList
      }
      .toList
    onStartLine match
      case List((name, keywordColumn)) if span.startColumn <= keywordColumn =>
        Present(packageName.fold(name)(packageName => s"$packageName.$name"))
      case _ => Absent

  private def moduleOf(normalizedPath: String): String =
    val marker      = "/src/main/java/"
    val markerIndex = normalizedPath.indexOf(marker)
    if markerIndex > 0 then normalizedPath.substring(0, markerIndex)
    else normalizedPath.split("/").headOption.filter(_.nonEmpty).getOrElse("root")
end ShapeIdentityAdapter
