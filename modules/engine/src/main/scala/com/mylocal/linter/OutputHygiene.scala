package com.mylocal.linter

import com.github.javaparser.ast.expr.MethodCallExpr
import com.mylocal.tooling.LintFinding

object OutputHygieneRules:
  val scanNoSystemOut: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodCalls.collect {
      case call if isSystemOutCall(call) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(call),
          rule = "NO_SYSTEM_OUT",
          message = s"Use Logger instead of ${call.toString}"
        )
    }

  private def isSystemOutCall(call: MethodCallExpr): Boolean =
    val qualifiedName =
      maybeFromOptional(call.getScope).map(scope => s"${scope.toString}.${call.getNameAsString}")
    qualifiedName.exists(qualifier =>
      Set("System.out.println", "System.err.println", "System.out.print", "System.err.print").contains(qualifier)
    )
end OutputHygieneRules
