package com.mylocal.linter

import com.github.javaparser.JavaParser
import com.github.javaparser.ast.CompilationUnit
import com.github.javaparser.ast.body.{FieldDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.{AssignExpr, MethodCallExpr}
import com.github.javaparser.ast.stmt.ReturnStmt
import com.github.javaparser.symbolsolver.resolution.typesolvers.CombinedTypeSolver
import com.mylocal.tooling.{LintFinding, RepoModule}
import kyo.Maybe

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
    module: RepoModule
)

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
