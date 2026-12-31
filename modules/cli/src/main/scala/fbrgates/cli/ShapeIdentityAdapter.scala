package fbrgates.cli

import com.mylocal.linter.EndpointRoutes
import fbrgates.rules.{EngineId, KeyCapability, KeyComponent, SemanticIdentity}
import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.{Files, Path}

object ShapeIdentityAdapter:

  val webServiceApiRuleId = "shape-webservice-must-be-under-api-package"
  val rawViewRuleId       = "shape-webservice-forbid-raw-view-message-body"

  val capabilities: Map[(EngineId, String), KeyCapability] = Map(
    (EngineId.AstGrep, webServiceApiRuleId) -> KeyCapability.Stable,
    (EngineId.AstGrep, rawViewRuleId)       -> KeyCapability.Stable
  )

  def stamp(root: Path, findings: List[Finding]): List[Finding] =
    findings.map { finding =>
      val identity =
        if finding.rule == webServiceApiRuleId then identityFor(root, finding)
        else if finding.rule == rawViewRuleId then rawViewIdentity(root, finding)
        else Absent
      identity match
        case Present(value) => finding.copy(semanticIdentity = Present(value))
        case Absent         => finding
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
  private def rawViewIdentity(root: Path, finding: Finding): Maybe[SemanticIdentity] =
    finding.span match
      case Absent => Absent
      case Present(span) =>
        Result
          .catching[Throwable](Files.readString(root.resolve(finding.file)))
          .toMaybe
          .flatMap(text => rawViewEndpoint(text, span))
          .map { case (qualifiedInterface, httpMethod, route, position, offendingType) =>
            SemanticIdentity(
              EngineId.AstGrep,
              rawViewRuleId,
              moduleOf(finding.file),
              List(
                KeyComponent("http", httpMethod),
                KeyComponent("interface", qualifiedInterface),
                KeyComponent("position", position),
                KeyComponent("route", route),
                KeyComponent("type", offendingType)
              )
            )
          }

  private final case class LexedSource(
      sanitizedLines: Vector[String],
      depthAtLineStart: Vector[Int],
      lineStarts: Vector[Int]
  )

  private def lex(source: String): LexedSource =
    val chars  = source.toCharArray
    val out    = chars.clone()
    val depths = scala.collection.mutable.ArrayBuffer(0)
    val starts = scala.collection.mutable.ArrayBuffer(0)
    var depth  = 0
    var state  = 0
    var index  = 0
    while index < chars.length do
      val current = chars(index)
      if state == 0 then
        if current == '"' then
          state = 1
          out(index) = ' '
        else if current == '\'' then
          state = 2
          out(index) = ' '
        else if current == '/' && index + 1 < chars.length && chars(index + 1) == '/' then
          state = 3
          out(index) = ' '
          out(index + 1) = ' '
          index += 1
        else if current == '/' && index + 1 < chars.length && chars(index + 1) == '*' then
          state = 4
          out(index) = ' '
          out(index + 1) = ' '
          index += 1
        else if current == '{' then depth += 1
        else if current == '}' then depth -= 1
      else if state == 3 then
        if current == '\n' then state = 0
        else out(index) = ' '
      else if state == 4 then
        if current == '*' && index + 1 < chars.length && chars(index + 1) == '/' then
          out(index) = ' '
          out(index + 1) = ' '
          index += 1
          state = 0
        else if current != '\n' then out(index) = ' '
      else
        val quote = if state == 1 then '"' else '\''
        if current == '\\' then
          out(index) = ' '
          if index + 1 < chars.length && chars(index + 1) != '\n' then
            out(index + 1) = ' '
            index += 1
        else if current == quote then
          state = 0
          out(index) = ' '
        else if current == '\n' then state = 0
        else out(index) = ' '
      end if
      if current == '\n' then
        depths += depth
        starts += index + 1
      index += 1
    end while
    LexedSource(new String(out).split("\n", -1).toVector, depths.toVector, starts.toVector)
  end lex

  private def blankAnnotations(line: String): String =
    val chars = line.toCharArray
    var index = 0
    while index < chars.length do
      if chars(index) == '@' then
        chars(index) = ' '
        index += 1
        while index < chars.length && (chars(index).isLetterOrDigit || chars(index) == '_' || chars(index) == '.') do
          chars(index) = ' '
          index += 1
        var parenDepth = 0
        var seenParen  = false
        while index < chars.length && (parenDepth > 0 || !seenParen) do
          if chars(index) == '(' then
            parenDepth += 1
            seenParen = true
          else if chars(index) == ')' then parenDepth -= 1
          chars(index) = ' '
          index += 1
      else index += 1
    new String(chars)
  end blankAnnotations

  private final case class MethodSpan(
      startLine: Int,
      endLine: Int,
      annotationTexts: Vector[String],
      joined: String,
      baseOffset: Int
  )

  private val interfacePattern =
    "(?:^|\\s)(?:public\\s+|final\\s+|abstract\\s+|strictfp\\s+)*interface\\s+(\\w+WebService)\\b".r
  private val pathLiteralPattern    = "@(?:[\\w]+\\.)*Path\\s*\\(\\s*\"([^\"]*)\"".r
  private val pathPresentPattern    = "@(?:[\\w]+\\.)*Path\\s*\\(".r
  private val annotationNamePattern = "@([\\w.]+)".r

  private def pathLiteralValue(texts: Vector[String]): Maybe[String] =
    val literals = texts.view.flatMap(pathLiteralPattern.findAllMatchIn(_)).map(_.group(1)).toList.distinct
    val hasPath  = texts.exists(pathPresentPattern.findFirstIn(_).isDefined)
    literals match
      case List(single)    => Present(single)
      case Nil if !hasPath => Present("")
      case _               => Absent

  private def httpVerb(texts: Vector[String]): Maybe[String] =
    val verbs = texts.view
      .flatMap(annotationNamePattern.findAllMatchIn(_))
      .map(_.group(1).split('.').last)
      .filter(Set("GET", "POST", "PUT", "DELETE", "PATCH").contains)
      .toList
    verbs match
      case List(single) => Present(single)
      case _            => Absent

  private def rawViewEndpoint(source: String, span: SourceSpan): Maybe[(String, String, String, String, String)] =
    val lexed        = lex(source)
    val origLines    = source.split("\n", -1).toVector
    val blankedLines = lexed.sanitizedLines.map(blankAnnotations)
    val spanOffset   = lexed.lineStarts.lift(span.startLine - 1).map(_ + span.startColumn - 1)
    Maybe.fromOption(spanOffset).flatMap { offset =>
      val hits = scala.collection.mutable.ArrayBuffer.empty[(String, String, String, String, String)]
      lexed.sanitizedLines.indices.foreach { index =>
        if lexed.depthAtLineStart(index) == 0 then
          interfacePattern.findFirstMatchIn(blankedLines(index)).foreach { _ =>
            interfaceSpan(lexed, origLines, blankedLines, index).foreach { iface =>
              if span.startLine > index + 1 && span.startLine < iface.endLine then
                iface.methods.foreach { method =>
                  if span.startLine >= method.startLine && span.startLine <= method.endLine then
                    val relative = offset - method.baseOffset
                    if relative >= 0 && relative < method.joined.length then
                      endpointPosition(method.joined, relative).foreach { case (position, offendingType) =>
                        httpVerb(method.annotationTexts).foreach { httpMethod =>
                          pathLiteralValue(method.annotationTexts).foreach { methodPath =>
                            val hit: (String, String, String, String, String) =
                              (
                                iface.qualifiedName,
                                httpMethod,
                                EndpointRoutes.normalize(iface.pathValue, methodPath),
                                position,
                                offendingType
                              )
                            hits += hit
                          }
                        }
                      }
                }
            }
          }
      }
      hits.toList.distinct match
        case List(single) => Present(single)
        case _            => Absent
    }
  end rawViewEndpoint

  private final case class InterfaceSpan(
      qualifiedName: String,
      pathValue: String,
      endLine: Int,
      methods: Vector[MethodSpan]
  )

  private def interfaceSpan(
      lexed: LexedSource,
      origLines: Vector[String],
      blankedLines: Vector[String],
      index: Int
  ): Maybe[InterfaceSpan] =
    val openLine =
      lexed.sanitizedLines.indices.drop(index).find(candidate => lexed.sanitizedLines(candidate).contains('{'))
    Maybe.fromOption(openLine).flatMap { open =>
      var end = open + 1
      while end < lexed.sanitizedLines.length && lexed.depthAtLineStart(end) > 0 do end += 1
      if end >= lexed.sanitizedLines.length then Absent
      else
        val nameMatch = interfacePattern.findFirstMatchIn(blankedLines(index))
        Maybe.fromOption(nameMatch).flatMap { ifaceMatch =>
          val simpleName = ifaceMatch.group(1)
          val packageName =
            origLines.view.flatMap(lineText => packagePattern.findFirstMatchIn(lineText)).map(_.group(1)).headOption
          val qualifiedName   = packageName.fold(simpleName)(packageName => s"$packageName.$simpleName")
          val annotationTexts = annotationBlockAbove(lexed, origLines, index)
          pathLiteralValue(annotationTexts).map { pathValue =>
            InterfaceSpan(qualifiedName, pathValue, end + 1, methodSpans(lexed, origLines, blankedLines, open, end))
          }
        }
    }
  end interfaceSpan

  private def annotationBlockAbove(lexed: LexedSource, origLines: Vector[String], index: Int): Vector[String] =
    val texts      = scala.collection.mutable.ArrayBuffer.empty[String]
    var cursor     = index - 1
    var parenDepth = 0
    var collecting = true
    while cursor >= 0 && collecting do
      val sanitized = lexed.sanitizedLines(cursor)
      parenDepth += sanitized.count(_ == '(') - sanitized.count(_ == ')')
      if parenDepth > 0 then
        texts.prepend(origLines(cursor))
        cursor -= 1
      else if sanitized.trim.startsWith("@") then
        texts.prepend(origLines(cursor))
        cursor -= 1
      else collecting = false
    val prefixEnd = blankAnnotations(lexed.sanitizedLines(index)).indexWhere(ch => ch != ' ' && ch != '\t')
    if prefixEnd > 0 then texts += origLines(index).substring(0, prefixEnd)
    texts.toVector
  end annotationBlockAbove

  private def methodSpans(
      lexed: LexedSource,
      origLines: Vector[String],
      blankedLines: Vector[String],
      openLine: Int,
      endLineExclusive: Int
  ): Vector[MethodSpan] =
    val methods = scala.collection.mutable.ArrayBuffer.empty[MethodSpan]
    var cursor  = openLine + 1
    while cursor < endLineExclusive do
      if lexed.depthAtLineStart(cursor) != 1 ||
        (blankedLines(cursor).trim.isEmpty && !lexed.sanitizedLines(cursor).trim.startsWith("@"))
      then cursor += 1
      else
        var annotationEnd = cursor
        var parenDepth    = 0
        var inAnnotation  = blankedLines(cursor).trim.isEmpty && lexed.sanitizedLines(cursor).trim.startsWith("@")
        while annotationEnd < endLineExclusive && inAnnotation do
          parenDepth += lexed.sanitizedLines(annotationEnd).count(_ == '(') - lexed
            .sanitizedLines(annotationEnd)
            .count(_ == ')')
          annotationEnd += 1
          inAnnotation = parenDepth > 0 || (annotationEnd < endLineExclusive && lexed
            .sanitizedLines(annotationEnd)
            .trim
            .startsWith("@") && blankedLines(annotationEnd).trim.isEmpty)
        val annotationTexts = (cursor until annotationEnd).map(origLines(_)).toVector
        var signatureEnd    = annotationEnd
        var terminated      = false
        while signatureEnd < endLineExclusive && !terminated do
          if lexed.sanitizedLines(signatureEnd).contains('{') || lexed.sanitizedLines(signatureEnd).contains(';') then
            terminated = true
          else signatureEnd += 1
        if terminated then
          val prefixEnd = blankedLines(annotationEnd).indexWhere(ch => ch != ' ' && ch != '\t')
          val sameLinePrefix =
            if lexed.sanitizedLines(annotationEnd).trim.startsWith("@") && prefixEnd > 0 then
              Vector(origLines(annotationEnd).substring(0, prefixEnd))
            else Vector.empty
          methods += MethodSpan(
            startLine = annotationEnd + 1,
            endLine = signatureEnd + 1,
            annotationTexts = annotationTexts ++ sameLinePrefix,
            joined = blankedLines.slice(annotationEnd, signatureEnd + 1).mkString("\n"),
            baseOffset = lexed.lineStarts(annotationEnd)
          )
          cursor = signatureEnd + 1
        else cursor = endLineExclusive
    end while
    methods.toVector
  end methodSpans

  private def endpointPosition(joined: String, relative: Int): Maybe[(String, String)] =
    val namePattern = "([A-Za-z_$][A-Za-z0-9_$]*)\\s*\\(".r
    Maybe.fromOption(namePattern.findFirstMatchIn(joined)).flatMap { nameMatch =>
      val nameStart = nameMatch.start(1)
      val parenOpen = joined.indexOf('(', nameStart)
      matchingParen(joined, parenOpen).flatMap { parenClose =>
        if relative < nameStart then returnPosition(joined.substring(0, nameStart), relative)
        else if relative > parenOpen && relative < parenClose then
          parameterPosition(joined.substring(parenOpen + 1, parenClose), relative - parenOpen - 1)
        else Absent
      }
    }
  end endpointPosition

  private def matchingParen(text: String, open: Int): Maybe[Int] =
    var depth = 0
    var index = open
    var found = Absent: Maybe[Int]
    while index < text.length && found.isEmpty do
      if text(index) == '(' then depth += 1
      else if text(index) == ')' then
        depth -= 1
        if depth == 0 then found = Present(index)
      index += 1
    found
  end matchingParen

  private def returnPosition(prefix: String, relative: Int): Maybe[(String, String)] =
    if prefix.contains('<') then Absent
    else
      Maybe.fromOption("([A-Za-z_$][\\w.]*)\\s*$".r.findFirstMatchIn(prefix)).flatMap { typeMatch =>
        val offendingType = typeMatch.group(1)
        if offendingType.endsWith("View") && relative >= typeMatch.start(1) then Present(("return", offendingType))
        else Absent
      }
  end returnPosition

  private def parameterPosition(parameters: String, relativeInList: Int): Maybe[(String, String)] =
    val boundaries        = scala.collection.mutable.ArrayBuffer.empty[Int]
    var depthParen        = 0
    var depthBracket      = 0
    var depthBrace        = 0
    var genericBeforeSpan = false
    var index             = 0
    while index < parameters.length do
      val current = parameters(index)
      if current == '<' && index <= relativeInList then genericBeforeSpan = true
      if current == '(' then depthParen += 1
      else if current == ')' then depthParen -= 1
      else if current == '[' then depthBracket += 1
      else if current == ']' then depthBracket -= 1
      else if current == '{' then depthBrace += 1
      else if current == '}' then depthBrace -= 1
      else if current == ',' && depthParen == 0 && depthBracket == 0 && depthBrace == 0 then boundaries += index
      index += 1
    if genericBeforeSpan || depthParen != 0 || depthBracket != 0 || depthBrace != 0 then Absent
    else
      val segmentIndex = boundaries.count(_ < relativeInList)
      val segmentStart = if segmentIndex == 0 then 0 else boundaries(segmentIndex - 1) + 1
      val segmentEnd   = boundaries.lift(segmentIndex).getOrElse(parameters.length)
      val segment      = parameters.substring(segmentStart, segmentEnd).trim
      val tokens       = segment.split("\\s+").filter(_.nonEmpty).toVector
      if tokens.size < 2 then Absent
      else
        val offendingType = tokens(tokens.size - 2).stripSuffix("...")
        if offendingType.contains('<') || offendingType.contains('[') || !offendingType.endsWith("View") then Absent
        else Present((s"parameter:$segmentIndex", offendingType))
  end parameterPosition
end ShapeIdentityAdapter
