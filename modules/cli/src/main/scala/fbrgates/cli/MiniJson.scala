package fbrgates.cli

enum JsonValue derives CanEqual:
  case Obj(fields: List[(String, JsonValue)])
  case Arr(items: List[JsonValue])
  case Str(value: String)
  case Num(value: Double)
  case Bool(value: Boolean)
  case Null

  def get(key: String): Option[JsonValue] = this match
    case JsonValue.Obj(fields) => fields.collectFirst { case (fieldName, fieldValue) if fieldName == key => fieldValue }
    case _                     => None

  def asString: Option[String] = this match
    case JsonValue.Str(value) => Some(value)
    case _                    => None

  def asLong: Option[Long] = this match
    case JsonValue.Num(value) => Some(value.toLong)
    case _                    => None

object MiniJson:

  def parse(input: String): Option[JsonValue] =
    val parser = new Parser(input)
    val value = parser.parseValue()
    value match
      case Some(parsed) if !parser.failed =>
        parser.skipWhitespace()
        if parser.isAtEnd then Some(parsed) else None
      case _ => None

  private final class Parser(input: String):
    private var index: Int = 0
    var failed: Boolean = false

    def isAtEnd: Boolean = index >= input.length

    def skipWhitespace(): Unit =
      var scanning = true
      while scanning && index < input.length do
        val current = input.charAt(index)
        if current == ' ' || current == '\n' || current == '\r' || current == '\t' then index += 1
        else scanning = false

    private def peek: Option[Char] =
      if index < input.length then Some(input.charAt(index)) else None

    def parseValue(): Option[JsonValue] =
      skipWhitespace()
      peek match
        case Some('{') => parseObject()
        case Some('[') => parseArray()
        case Some('"') => parseString().map(JsonValue.Str(_))
        case Some('t') => parseLiteral("true", JsonValue.Bool(true))
        case Some('f') => parseLiteral("false", JsonValue.Bool(false))
        case Some('n') => parseLiteral("null", JsonValue.Null)
        case Some(_)   => parseNumber()
        case None =>
          failed = true
          None

    private def parseLiteral(word: String, value: JsonValue): Option[JsonValue] =
      if input.regionMatches(index, word, 0, word.length) then
        index += word.length
        Some(value)
      else
        failed = true
        None

    private def parseNumber(): Option[JsonValue] =
      val start = index
      var scanning = true
      while scanning && index < input.length do
        val current = input.charAt(index)
        if current == '-' || current == '+' || current == '.' || current == 'e' || current == 'E' || current.isDigit then index += 1
        else scanning = false
      if index == start then
        failed = true
        None
      else
        scala.util.Try(input.substring(start, index).toDouble).toOption.map(JsonValue.Num(_))

    private def parseObject(): Option[JsonValue] =
      index += 1
      skipWhitespace()
      val fields = scala.collection.mutable.ListBuffer.empty[(String, JsonValue)]
      var finished = false
      if peek.contains('}') then
        index += 1
        finished = true
      while !finished && !failed do
        skipWhitespace()
        parseString() match
          case Some(key) =>
            skipWhitespace()
            if peek.contains(':') then
              index += 1
              parseValue() match
                case Some(value) => fields += (key -> value)
                case None => failed = true
            else failed = true
          case None => failed = true
        if !failed && !finished then
          skipWhitespace()
          peek match
            case Some(',') => index += 1
            case Some('}') =>
              index += 1
              finished = true
            case _ => failed = true
      if failed then None else Some(JsonValue.Obj(fields.toList))

    private def parseArray(): Option[JsonValue] =
      index += 1
      skipWhitespace()
      val items = scala.collection.mutable.ListBuffer.empty[JsonValue]
      var finished = false
      if peek.contains(']') then
        index += 1
        finished = true
      while !finished && !failed do
        parseValue() match
          case Some(value) => items += value
          case None => failed = true
        if !failed && !finished then
          skipWhitespace()
          peek match
            case Some(',') => index += 1
            case Some(']') =>
              index += 1
              finished = true
            case _ => failed = true
      if failed then None else Some(JsonValue.Arr(items.toList))

    private def parseString(): Option[String] =
      if !peek.contains('"') then
        failed = true
        None
      else
        index += 1
        val builder = new StringBuilder
        var finished = false
        while !finished && !failed && index < input.length do
          val current = input.charAt(index)
          if current == '"' then
            index += 1
            finished = true
          else if current == '\\' then
            index += 1
            if index >= input.length then failed = true
            else
              input.charAt(index) match
                case '"' => builder.append('"'); index += 1
                case '\\' => builder.append('\\'); index += 1
                case '/' => builder.append('/'); index += 1
                case 'b' => builder.append('\b'); index += 1
                case 'f' => builder.append('\f'); index += 1
                case 'n' => builder.append('\n'); index += 1
                case 'r' => builder.append('\r'); index += 1
                case 't' => builder.append('\t'); index += 1
                case 'u' =>
                  if index + 4 < input.length + 1 && index + 5 <= input.length then
                    val hex = input.substring(index + 1, index + 5)
                    scala.util.Try(Integer.parseInt(hex, 16)).toOption match
                      case Some(code) => builder.append(code.toChar); index += 5
                      case None => failed = true
                  else failed = true
                case _ => failed = true
          else
            builder.append(current)
            index += 1
        if failed || !finished then None else Some(builder.toString)