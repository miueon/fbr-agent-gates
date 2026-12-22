package com.mylocal.linter

import com.github.javaparser.ast.expr.MethodCallExpr
import com.mylocal.tooling.LintFinding

object OutputHygieneRules:
  val scanNoSystemOut: RuleScan = (context, fileIndex, _) =>
    fileIndex.methodCalls.collect {
      case call
          if Set("System.out.println", "System.err.println", "System.out.print", "System.err.print").contains(
            call.toString
          ) =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(call),
          rule = "NO_SYSTEM_OUT",
          message = s"Use Logger instead of ${call.toString}"
        )
    }
