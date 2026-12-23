package fbrgates.rules

import kyo.{Absent, Maybe, Present}

enum EngineId derives CanEqual:
  case AstGrep, JavaLint, ErrorProne

  def render: String = this match
    case EngineId.AstGrep    => "ast-grep"
    case EngineId.JavaLint   => "java-lint"
    case EngineId.ErrorProne => "error-prone"

object EngineId:

  def fromRender(value: String): Maybe[EngineId] =
    value.trim.toLowerCase match
      case "ast-grep"    => Present(EngineId.AstGrep)
      case "java-lint"   => Present(EngineId.JavaLint)
      case "error-prone" => Present(EngineId.ErrorProne)
      case _             => Absent
