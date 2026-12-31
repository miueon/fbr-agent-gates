package fbrgates.cli

import kyo.{Absent, Maybe, Present, Result}

import java.nio.file.Path
import scala.collection.mutable.ListBuffer

object JsonSupport:

  def rejectDuplicateKeys(file: Path, text: String): Result[ProjectPolicyError, Unit] =
    val scanner = new DuplicateKeyScanner(text)
    scanner.scanObject(0, "") match
      case Result.Failure(error) => Result.fail(ProjectPolicyError(file, error, "duplicate JSON key"))
      case Result.Success(_) if scanner.malformed =>
        Result.fail(ProjectPolicyError(file, "<file>", "malformed JSON (duplicate scan)"))
      case Result.Success(_) => Result.succeed(())

  def rejectUnknownFields(file: Path, text: String): Result[ProjectPolicyError, Unit] =
    val scanner = new DuplicateKeyScanner(text)
    scanner.scanTopLevel(text) match
      case Result.Failure(key) =>
        if key.startsWith("rules.") then Result.fail(ProjectPolicyError(file, key, "unknown policy field"))
        else Result.fail(ProjectPolicyError(file, key, "unknown policy field (top level allows only 'rules')"))
      case Result.Success(_) => Result.succeed(())

  private final class DuplicateKeyScanner(text: String):
    var pos: Int           = 0
    var malformed: Boolean = false

    private def skipWs(): Unit =
      while pos < text.length && text.charAt(pos).isWhitespace do pos += 1

    private def parseString(): String =
      skipWs()
      val sb = new StringBuilder
      if pos >= text.length || text.charAt(pos) != '"' then
        malformed = true; ""
      else
        pos += 1
        var done = false
        while !done && pos < text.length do
          val ch = text.charAt(pos)
          if ch == '\\' then
            if pos + 1 < text.length then
              sb.append(text.charAt(pos + 1)); pos += 2
            else
              malformed = true; pos += 1
          else if ch == '"' then
            pos += 1; done = true
          else
            sb.append(ch); pos += 1
        if !done then malformed = true
        sb.toString
    end parseString

    private def skipValue(): Unit =
      skipWs()
      if pos >= text.length then malformed = true
      else if text.charAt(pos) == '"' then
        parseString(); ()
      else if text.charAt(pos) == '{' || text.charAt(pos) == '[' then
        val openChar = text.charAt(pos)
        val close    = if openChar == '{' then '}' else ']'
        var depth    = 0
        var done     = false
        while !done && pos < text.length do
          val c = text.charAt(pos)
          if c == '"' then parseString()
          else if c == openChar then
            depth += 1; pos += 1
          else if c == close then
            depth -= 1; pos += 1; if depth == 0 then done = true
          else pos += 1
        if !done then malformed = true
      else
        while pos < text.length && !text.charAt(pos).isWhitespace && text.charAt(pos) != ',' && text.charAt(
            pos
          ) != '}' && text.charAt(pos) != ']'
        do pos += 1
      end if
    end skipValue

    def scanTopLevel(source: String): Result[String, Unit] =
      val keys = topLevelKeys(source)
      Maybe.fromOption(keys.find(k => k != "rules")) match
        case Present(bad) => Result.fail(bad)
        case Absent =>
          val ruleFields = ruleOverrideKeys(source)
          val allowed    = Set("enabled", "severity", "include", "exclude", "options")
          Maybe.fromOption(
            ruleFields.collectFirst { case (path, key) if !allowed.contains(key) => path + "." + key }
          ) match
            case Present(bad) => Result.fail(bad)
            case Absent       => Result.succeed(())

    private def topLevelKeys(source: String): List[String] =
      val s = new DuplicateKeyScannerShim(source)
      s.topKeys()

    private def ruleOverrideKeys(source: String): List[(String, String)] =
      val s = new DuplicateKeyScannerShim(source)
      s.overrideKeys()

    def scanObject(depth: Int, path: String): Result[String, Unit] =
      if depth > 64 then
        malformed = true; Result.succeed(())
      else
        skipWs()
        if pos >= text.length then
          malformed = true; Result.succeed(())
        else if text.charAt(pos) != '{' then Result.succeed(())
        else
          pos += 1
          val keys                         = scala.collection.mutable.Set.empty[String]
          var result: Result[String, Unit] = Result.succeed(())
          var more                         = true
          while more && result.isSuccess do
            skipWs()
            if pos < text.length && text.charAt(pos) == '}' then
              pos += 1; more = false
            else if pos >= text.length then
              malformed = true; more = false
            else
              val key = parseString()
              if keys.contains(key) then result = Result.fail(keyPath(path, key))
              else
                keys += key
                skipWs()
                if pos < text.length && text.charAt(pos) == ':' then pos += 1 else malformed = true
                skipWs()
                if pos < text.length && text.charAt(pos) == '{' then
                  scanObject(depth + 1, keyPath(path, key)) match
                    case Result.Failure(error) => result = Result.fail(error)
                    case Result.Success(_)     => ()
                else skipValue()
                skipWs()
                if pos < text.length && text.charAt(pos) == ',' then pos += 1
                else if pos >= text.length then more = false
            end if
          end while
          result
        end if

    private def keyPath(path: String, key: String): String =
      if path.isEmpty then key else path + "." + key
  end DuplicateKeyScanner

  private final class DuplicateKeyScannerShim(source: String):
    private var pos: Int = 0

    private def skipWs(): Unit =
      while pos < source.length && source.charAt(pos).isWhitespace do pos += 1

    private def parseString(): String =
      skipWs()
      val sb = new StringBuilder
      if pos < source.length && source.charAt(pos) == '"' then
        pos += 1
        var done = false
        while !done && pos < source.length do
          val ch = source.charAt(pos)
          if ch == '\\' then
            if pos + 1 < source.length then
              sb.append(source.charAt(pos + 1)); pos += 2
            else pos += 1
          else if ch == '"' then
            pos += 1; done = true
          else
            sb.append(ch); pos += 1
      sb.toString

    private def skipValue(): Unit =
      skipWs()
      if pos < source.length then
        val openChar = source.charAt(pos)
        if openChar == '"' then parseString()
        else if openChar == '{' || openChar == '[' then
          val close = if openChar == '{' then '}' else ']'
          var depth = 0
          var done  = false
          while !done && pos < source.length do
            val c = source.charAt(pos)
            if c == '"' then parseString()
            else if c == openChar then
              depth += 1; pos += 1
            else if c == close then
              depth -= 1; pos += 1; if depth == 0 then done = true
            else pos += 1
        else
          while pos < source.length && !source.charAt(pos).isWhitespace && source.charAt(pos) != ',' && source.charAt(
              pos
            ) != '}' && source.charAt(pos) != ']'
          do pos += 1
      end if
    end skipValue

    def topKeys(): List[String] =
      val out = ListBuffer.empty[String]
      skipWs()
      if pos < source.length && source.charAt(pos) == '{' then
        pos += 1
        var more = true
        while more do
          skipWs()
          if pos < source.length && source.charAt(pos) == '}' then
            pos += 1; more = false
          else if pos >= source.length then more = false
          else
            out += parseString()
            skipWs()
            if pos < source.length && source.charAt(pos) == ':' then pos += 1
            skipValue()
            skipWs()
            if pos < source.length && source.charAt(pos) == ',' then pos += 1
            else if pos >= source.length then more = false
      out.toList
    end topKeys

    def overrideKeys(): List[(String, String)] =
      val out = ListBuffer.empty[(String, String)]
      skipWs()
      if pos < source.length && source.charAt(pos) == '{' then
        pos += 1
        var topMore = true
        while topMore do
          skipWs()
          if pos < source.length && source.charAt(pos) == '}' then
            pos += 1; topMore = false
          else if pos >= source.length then topMore = false
          else
            val topKey = parseString()
            skipWs()
            if pos < source.length && source.charAt(pos) == ':' then pos += 1
            if topKey == "rules" then scanRulesObject(out)
            else skipValue()
            skipWs()
            if pos < source.length && source.charAt(pos) == ',' then pos += 1
      out.toList
    end overrideKeys

    private def scanRulesObject(out: ListBuffer[(String, String)]): Unit =
      skipWs()
      if pos < source.length && source.charAt(pos) == '{' then
        pos += 1
        var more = true
        while more do
          skipWs()
          if pos < source.length && source.charAt(pos) == '}' then
            pos += 1; more = false
          else if pos >= source.length then more = false
          else
            val engine = parseString()
            skipWs()
            if pos < source.length && source.charAt(pos) == ':' then pos += 1
            scanEngineObject(engine, out)
            skipWs()
            if pos < source.length && source.charAt(pos) == ',' then pos += 1

    private def scanEngineObject(engine: String, out: ListBuffer[(String, String)]): Unit =
      skipWs()
      if pos < source.length && source.charAt(pos) == '{' then
        pos += 1
        var more = true
        while more do
          skipWs()
          if pos < source.length && source.charAt(pos) == '}' then
            pos += 1; more = false
          else if pos >= source.length then more = false
          else
            val rule = parseString()
            skipWs()
            if pos < source.length && source.charAt(pos) == ':' then pos += 1
            scanRuleObject(engine, rule, out)
            skipWs()
            if pos < source.length && source.charAt(pos) == ',' then pos += 1

    private def scanRuleObject(engine: String, rule: String, out: ListBuffer[(String, String)]): Unit =
      skipWs()
      if pos < source.length && source.charAt(pos) == '{' then
        pos += 1
        var more = true
        while more do
          skipWs()
          if pos < source.length && source.charAt(pos) == '}' then
            pos += 1; more = false
          else if pos >= source.length then more = false
          else
            val key = parseString()
            out += ((s"rules.$engine.$rule", key))
            skipWs()
            if pos < source.length && source.charAt(pos) == ':' then pos += 1
            skipValue()
            skipWs()
            if pos < source.length && source.charAt(pos) == ',' then pos += 1
  end DuplicateKeyScannerShim
end JsonSupport
