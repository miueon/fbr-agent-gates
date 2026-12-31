package fbrgates.rules

import kyo.{Absent, Maybe, Present, Result}

enum LedgerCodecError derives CanEqual:
  case UnsupportedVersion(found: String)
  case MissingHeader
  case MalformedLine(lineNumber: Int, text: String)
  case UnknownEngine(lineNumber: Int, render: String)
  case DuplicateRow(lineNumber: Int, identity: SemanticIdentity)
  case InvalidIdentity(lineNumber: Int, reason: String)

  def code: String = this match
    case LedgerCodecError.UnsupportedVersion(_) => "UNSUPPORTED_VERSION"
    case LedgerCodecError.MissingHeader         => "MISSING_HEADER"
    case LedgerCodecError.MalformedLine(_, _)   => "MALFORMED_LINE"
    case LedgerCodecError.UnknownEngine(_, _)   => "UNKNOWN_ENGINE"
    case LedgerCodecError.DuplicateRow(_, _)    => "DUPLICATE_ROW"
    case LedgerCodecError.InvalidIdentity(_, _) => "INVALID_IDENTITY"

  def message: String = this match
    case LedgerCodecError.UnsupportedVersion(found) =>
      s"unsupported ledger schema version: $found"
    case LedgerCodecError.MissingHeader =>
      "missing ledger schema header"
    case LedgerCodecError.MalformedLine(lineNumber, text) =>
      s"malformed ledger line $lineNumber: $text"
    case LedgerCodecError.UnknownEngine(lineNumber, render) =>
      s"unknown engine on ledger line $lineNumber: $render"
    case LedgerCodecError.DuplicateRow(lineNumber, identity) =>
      s"duplicate ledger row on line $lineNumber: ${identity.engine.render}:${identity.ruleId}@${identity.module}"
    case LedgerCodecError.InvalidIdentity(lineNumber, reason) =>
      s"invalid identity on ledger line $lineNumber: $reason"
end LedgerCodecError

object RatchetLedgerCodec:

  val schemaVersion: String = "fbr-gates.project-ledger/v2"
  val header: String        = "fbr-gates-project-ledger"

  def encode(identitySet: IdentitySet): String =
    val lines = identitySet.entries.map(encodeEntry)
    (header :: schemaVersion :: lines).mkString("\n") + "\n"

  def decode(text: String): Result[LedgerCodecError, IdentitySet] =
    val rawLines = text.split("\n", -1).toList
    val lines =
      if rawLines.lastOption.contains("") then rawLines.dropRight(1) else rawLines
    val blankFound: Maybe[Int] =
      lines.zipWithIndex.foldLeft(Absent: Maybe[Int]) { case (found, (line, index)) =>
        if found.isEmpty && line.trim.isEmpty then Present(index + 1) else found
      }
    blankFound match
      case Present(blankLine) =>
        Result.fail(LedgerCodecError.MalformedLine(blankLine, "blank line"))
      case Absent =>
        lines match
          case Nil =>
            Result.fail(LedgerCodecError.MissingHeader)
          case first :: _ if first != header =>
            Result.fail(LedgerCodecError.MissingHeader)
          case _ :: second :: entryLines =>
            if second != schemaVersion then Result.fail(LedgerCodecError.UnsupportedVersion(second))
            else decodeEntries(entryLines)
          case _ =>
            Result.fail(LedgerCodecError.MissingHeader)
  end decode

  private def decodeEntries(entryLines: List[String]): Result[LedgerCodecError, IdentitySet] =
    val parsed = entryLines.zipWithIndex.map { case (line, index) =>
      decodeEntry(line, index + 3)
    }
    var failure: Maybe[LedgerCodecError] = Absent
    parsed.foreach { result =>
      result match
        case Result.Failure(error) if failure.isEmpty => failure = Present(error)
        case _                                        => ()
    }
    failure match
      case Present(error) => Result.fail(error)
      case Absent =>
        val identities = parsed.flatMap { result =>
          result match
            case Result.Success(identity) => List(identity)
            case _                        => Nil
        }
        val sorted = IdentitySet.canonicalize(identities)
        if identities.distinct.size != identities.size then
          val duplicate = identities
            .groupMapReduce(identity => identity)(_ => 1)(_ + _)
            .collectFirst {
              case (identity, count) if count > 1 => identity
            }
            .get
          val duplicateLine = entryLines.zipWithIndex
            .collectFirst {
              case (_, index) if identities(index) == duplicate => index + 3
            }
            .getOrElse(0)
          Result.fail(LedgerCodecError.DuplicateRow(duplicateLine, duplicate))
        else if identities != sorted then
          val offending = entryLines.zipWithIndex
            .collectFirst {
              case (line, index) if encodeEntry(identities(index)) != line => index + 3
            }
            .getOrElse(0)
          Result.fail(LedgerCodecError.MalformedLine(offending, "ledger rows must be in canonical order"))
        else Result.succeed(IdentitySet.withSorted(identities))
        end if
    end match
  end decodeEntries

  private def encodeEntry(identity: SemanticIdentity): String =
    val components = identity.components
      .map { component =>
        s"${escape(component.name)}=${escape(component.value)}"
      }
      .mkString(",")
    s"${identity.engine.render}|${escape(identity.ruleId)}|${escape(identity.module)}|$components"

  private def decodeEntry(line: String, lineNumber: Int): Result[LedgerCodecError, SemanticIdentity] =
    splitEscaped(line, '|') match
      case fields if fields.size == 4 =>
        val engineRender :: ruleIdRaw :: moduleRaw :: componentsRaw :: Nil = fields
        EngineId.fromRender(engineRender.trim) match
          case Absent =>
            Result.fail(LedgerCodecError.UnknownEngine(lineNumber, engineRender.trim))
          case Present(engine) =>
            splitEscaped(componentsRaw, ',') match
              case componentTexts if componentTexts.nonEmpty =>
                val components = componentTexts.map { text =>
                  val separator = indexOfUnescaped(text, '=')
                  if separator < 0 then Absent
                  else
                    val name  = unescape(text.substring(0, separator))
                    val value = unescape(text.substring(separator + 1))
                    if name.trim.isEmpty || value.isEmpty then Absent
                    else Present(KeyComponent(name, value))
                }
                if components.exists(_.isEmpty) then Result.fail(LedgerCodecError.MalformedLine(lineNumber, line))
                else
                  val componentValues = components.flatMap(_.toList)
                  val ruleId          = unescape(ruleIdRaw)
                  val module          = unescape(moduleRaw)
                  try
                    val identity = SemanticIdentity(engine, ruleId, module, componentValues)
                    if encodeEntry(identity) != line then
                      Result.fail(
                        LedgerCodecError.InvalidIdentity(lineNumber, "ledger row is not in canonical encoded form")
                      )
                    else Result.succeed(identity)
                  catch
                    case error: IllegalArgumentException =>
                      Result.fail(LedgerCodecError.InvalidIdentity(lineNumber, error.getMessage))
              case _ =>
                Result.fail(LedgerCodecError.MalformedLine(lineNumber, line))
        end match
      case _ =>
        Result.fail(LedgerCodecError.MalformedLine(lineNumber, line))

  private def escape(value: String): String =
    value
      .replace("\\", "\\\\")
      .replace("|", "\\|")
      .replace(",", "\\,")
      .replace("=", "\\=")
      .replace("\n", "\\n")
      .replace("\r", "\\r")

  private def unescape(value: String): String =
    val builder = new StringBuilder
    var index   = 0
    while index < value.length do
      val char = value.charAt(index)
      if char == '\\' && index + 1 < value.length then
        value.charAt(index + 1) match
          case 'n'   => builder.append('\n')
          case 'r'   => builder.append('\r')
          case other => builder.append(other)
        index += 2
      else
        builder.append(char)
        index += 1
    builder.toString

  private def splitEscaped(value: String, delimiter: Char): List[String] =
    val parts   = scala.collection.mutable.ListBuffer.empty[String]
    val current = new StringBuilder
    var index   = 0
    while index < value.length do
      val char = value.charAt(index)
      if char == '\\' && index + 1 < value.length then
        current.append(char)
        current.append(value.charAt(index + 1))
        index += 2
      else if char == delimiter then
        parts += current.toString
        current.clear()
        index += 1
      else
        current.append(char)
        index += 1
    parts += current.toString
    parts.toList

  private def indexOfUnescaped(value: String, target: Char): Int =
    var index = 0
    var found = -1
    while index < value.length && found < 0 do
      val char = value.charAt(index)
      if char == '\\' && index + 1 < value.length then index += 2
      else if char == target then found = index
      else index += 1
    found
end RatchetLedgerCodec
