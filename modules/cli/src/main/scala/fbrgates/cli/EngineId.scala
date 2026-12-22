package fbrgates.cli

enum EngineId derives CanEqual:
  case AstGrep, JavaLint, ErrorProne

  def render: String = this match
    case EngineId.AstGrep    => "ast-grep"
    case EngineId.JavaLint   => "java-lint"
    case EngineId.ErrorProne => "error-prone"

object EngineId:

  def fromRender(value: String): Option[EngineId] =
    value.trim.toLowerCase match
      case "ast-grep"    => Some(EngineId.AstGrep)
      case "java-lint"   => Some(EngineId.JavaLint)
      case "error-prone" => Some(EngineId.ErrorProne)
      case _             => None
