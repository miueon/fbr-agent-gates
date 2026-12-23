package fbrgates.rules

import kyo.{Absent, Maybe, Present}

enum Severity derives CanEqual:
  case Error, Warning, Info, Hint

  def render: String = this match
    case Severity.Error   => "error"
    case Severity.Warning => "warning"
    case Severity.Info    => "info"
    case Severity.Hint    => "hint"

object Severity:

  def fromRender(value: String): Maybe[Severity] =
    value.trim.toLowerCase match
      case "error"            => Present(Severity.Error)
      case "warning" | "warn" => Present(Severity.Warning)
      case "info"             => Present(Severity.Info)
      case "hint"             => Present(Severity.Hint)
      case _                  => Absent
