package com.mylocal.linter

import com.github.javaparser.ast.Node
import com.github.javaparser.ast.body.{ClassOrInterfaceDeclaration, ConstructorDeclaration, MethodDeclaration}
import com.github.javaparser.ast.stmt.{
  BlockStmt,
  CatchClause,
  DoStmt,
  ForEachStmt,
  ForStmt,
  IfStmt,
  SwitchEntry,
  SynchronizedStmt,
  TryStmt,
  WhileStmt
}
import com.mylocal.tooling.LintFinding
import fbrgates.rules.{
  EngineId,
  EnrollableFinding,
  EnrollmentError,
  IdentityEnrollment,
  KeyCapability,
  KeyComponent,
  SemanticIdentity
}
import kyo.{Absent, Maybe, Present, Result}

import scala.jdk.CollectionConverters.*

object JavaLintKeyProviders:

  val serviceOwnerNamingGrammarRuleId: String  = "service-owner-naming-grammar"
  val containerTypePostfixNamingRuleId: String = "container-type-postfix-naming"
  val sharedResponseDeclarationRuleId: String  = "webservice-shared-response-declaration"
  val deterministicSchemaStyleRuleId: String   = "deterministic-schema-style"

  val capabilities: Map[(EngineId, String), KeyCapability] = Map(
    (EngineId.JavaLint, serviceOwnerNamingGrammarRuleId)  -> KeyCapability.Stable,
    (EngineId.JavaLint, containerTypePostfixNamingRuleId) -> KeyCapability.Stable,
    (EngineId.JavaLint, sharedResponseDeclarationRuleId)  -> KeyCapability.Stable,
    (EngineId.JavaLint, deterministicSchemaStyleRuleId)   -> KeyCapability.Stable
  )

  def enroll(finding: LintFinding, module: String): Result[EnrollmentError, SemanticIdentity] =
    IdentityEnrollment.enroll(
      EnrollableFinding(EngineId.JavaLint, finding.rule, module, finding.identity),
      capabilities
    )

  def localScopeIdentity(
      context: JavaLintContext,
      node: Node,
      variableName: String,
      subcheck: String
  ): Maybe[SemanticIdentity] =
    val segments              = scala.collection.mutable.ListBuffer.empty[String]
    var child: Node           = node
    var method: Maybe[String] = Absent
    var done                  = false
    while !done do
      child.getParentNode.toMaybe match
        case Absent => done = true
        case Present(parent) =>
          parent match
            case methodDecl: MethodDeclaration =>
              method = Present(methodSignature(methodDecl))
              done = true
            case ctorDecl: ConstructorDeclaration =>
              method = Present(methodSignature(ctorDecl))
              done = true
            case _ =>
              segments.prepend(segmentOf(parent, child))
              child = parent
    method.flatMap { signature =>
      val scope = segments.mkString("/")
      if variableName.isEmpty || scope.isEmpty then Absent
      else
        Present(
          SemanticIdentity(
            engine = EngineId.JavaLint,
            ruleId = containerTypePostfixNamingRuleId,
            module = context.module.path,
            components = List(
              KeyComponent("variable", variableName),
              KeyComponent("subcheck", subcheck),
              KeyComponent("method", signature),
              KeyComponent("scope", scope)
            )
          )
        )
    }
  end localScopeIdentity

  private def ownerName(node: Node): String =
    node.findAncestor(classOf[ClassOrInterfaceDeclaration]).toMaybe.map(_.getNameAsString).getOrElse("?")

  private def methodSignature(methodDecl: MethodDeclaration): String =
    val params = methodDecl.getParameters.asScala.map(_.getType.asString).mkString(",")
    s"${ownerName(methodDecl)}.${methodDecl.getNameAsString}($params)"

  private def methodSignature(ctorDecl: ConstructorDeclaration): String =
    val params = ctorDecl.getParameters.asScala.map(_.getType.asString).mkString(",")
    val init   = 60.toChar.toString + "init" + 62.toChar.toString
    s"${ownerName(ctorDecl)}.$init($params)"

  private def segmentOf(parent: Node, child: Node): String =
    parent match
      case s: IfStmt =>
        if child eq s.getThenStmt then "if.then"
        else if elseBranchOf(s, child) then "if.else"
        else "if.condition"
      case s: BlockStmt =>
        val index = s.getStatements.asScala.indexWhere(stmt => stmt.asInstanceOf[Node] eq child)
        s"block[$index]"
      case _: WhileStmt | _: DoStmt | _: ForStmt | _: ForEachStmt => "loop.body"
      case s: TryStmt =>
        if child eq s.getTryBlock then "try.block"
        else if child.isInstanceOf[CatchClause] then "try.catch"
        else if s.getFinallyBlock.toMaybe.exists(_ eq child) then "try.finally"
        else "try.other"
      case _: CatchClause      => "catch.body"
      case _: SwitchEntry      => "switch.case"
      case _: SynchronizedStmt => "sync.body"
      case _                   => parent.getClass.getSimpleName

  private def elseBranchOf(s: IfStmt, child: Node): Boolean =
    s.getElseStmt.toMaybe.exists(_ eq child)
end JavaLintKeyProviders
