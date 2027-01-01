package com.mylocal.linter

import com.github.javaparser.JavaParser
import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.body.{FieldDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.{AssignExpr, MethodCallExpr}
import com.github.javaparser.ast.stmt.ReturnStmt
import com.github.javaparser.symbolsolver.resolution.typesolvers.CombinedTypeSolver
import com.mylocal.tooling.{LintFinding, RepoModule}
import fbrgates.rules.Severity
import kyo.{Absent, Maybe, Present}

import java.nio.file.Path

type RuleScan = (JavaLintContext, JavaLintFileIndex, Maybe[JavaLintSemanticMemo]) => Seq[LintFinding]

enum JavaLintPhase:
  case SyntaxOnly, Semantic

enum JavaLintAstNeed:
  case MethodCalls, MethodDeclarations, FieldDeclarations, ReturnStatements, Assignments

final case class JavaLintContext(
    root: Path,
    displayPath: String,
    absolutePath: Path,
    module: RepoModule,
    bindings: Map[String, JavaLintRuleBinding] = Map.empty
)

enum ConfiguredSeverity:
  case Error, Warning, Off

  def severity: Maybe[Severity] = this match
    case ConfiguredSeverity.Error   => Present(Severity.Error)
    case ConfiguredSeverity.Warning => Present(Severity.Warning)
    case ConfiguredSeverity.Off     => Absent

final case class JavaLintRuleBinding(
    isEnabled: Boolean,
    severity: Maybe[Severity],
    include: List[String],
    exclude: List[String],
    staticPostfixes: Maybe[Set[String]],
    containerOptionalPostfix: Maybe[String] = Absent,
    containerMapPostfix: Maybe[String] = Absent,
    pluralExceptions: Maybe[Set[String]] = Absent,
    schedulerAccessors: Maybe[Set[String]] = Absent,
    forbiddenJavaSuffixes: Maybe[Set[String]] = Absent,
    forbiddenSerializedSuffixes: Maybe[Set[String]] = Absent,
    auditGroups: Maybe[List[(String, String)]] = Absent,
    subcheckSeverities: Map[String, ConfiguredSeverity] = Map.empty
):
  def subcheckSeverity(subcheck: String, default: ConfiguredSeverity): Maybe[Severity] =
    subcheckSeverities.get(subcheck).getOrElse(default).severity
end JavaLintRuleBinding

def subcheckSeverityOf(
    context: JavaLintContext,
    ruleId: String,
    subcheck: String,
    default: ConfiguredSeverity
): Maybe[Severity] =
  Maybe.fromOption(context.bindings.get(ruleId)) match
    case Present(binding) => binding.subcheckSeverity(subcheck, default)
    case Absent           => default.severity

object PolicyGlob:

  def matches(pattern: String, path: String): Boolean =
    patternToRegex(pattern).matcher(path).matches()

  private def patternToRegex(pattern: String): java.util.regex.Pattern =
    val out = new StringBuilder
    var i   = 0
    while i < pattern.length do
      pattern.charAt(i) match
        case '*' =>
          if i + 1 < pattern.length && pattern.charAt(i + 1) == '*' then
            if i + 2 < pattern.length && pattern.charAt(i + 2) == '/' then
              out.append("(?:.*/)?")
              i += 3
            else
              out.append(".*")
              i += 2
          else
            out.append("[^/]*")
            i += 1
        case '?' =>
          out.append("[^/]")
          i += 1
        case c =>
          out.append(java.util.regex.Pattern.quote(c.toString))
          i += 1
    java.util.regex.Pattern.compile(out.toString)
  end patternToRegex
end PolicyGlob

final case class JavaLintRule(
    id: String,
    description: String,
    phase: JavaLintPhase,
    needs: Set[JavaLintAstNeed],
    aliases: Set[String] = Set.empty,
    applicable: JavaLintContext => Boolean = _ => true,
    scan: RuleScan
)

final case class JavaLintFileIndex(
    compilationUnit: CompilationUnit,
    methodCalls: Seq[MethodCallExpr],
    methodDeclarations: Seq[MethodDeclaration],
    fieldDeclarations: Seq[FieldDeclaration],
    returnStatements: Seq[ReturnStmt],
    assignmentExpressions: Seq[AssignExpr],
    packageName: String
)

final case class PreparedFileScan(
    context: JavaLintContext,
    rules: Seq[JavaLintRule],
    needs: Set[JavaLintAstNeed]
)

final case class SemanticModuleScan(
    module: RepoModule,
    fileScans: Seq[PreparedFileScan],
    sourceRoots: Seq[Path],
    externalClasspath: Seq[Path],
    dependents: Seq[RepoModule]
)

final case class ModuleSemanticEnv(
    module: RepoModule,
    parser: JavaParser,
    typeSolver: CombinedTypeSolver
)

final case class FileScanResult(
    findings: Seq[LintFinding],
    errors: Seq[String]
):
  def combine(other: FileScanResult): FileScanResult =
    FileScanResult(findings ++ other.findings, errors ++ other.errors)

object FileScanResult:
  val empty = FileScanResult(Nil, Nil)

final case class PreparedScan(
    errors: Seq[String],
    syntaxFileScans: Seq[PreparedFileScan],
    semanticModuleScans: Seq[SemanticModuleScan],
    syntaxMaxWorkers: Int,
    semanticMaxWorkers: Int,
    incompleteSemanticExecution: List[String]
)

val adHocModuleName = ":adhoc"
