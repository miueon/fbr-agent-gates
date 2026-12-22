package com.mylocal.linter

import com.github.javaparser.ast.body.VariableDeclarator
import com.github.javaparser.ast.expr.{Expression, MethodCallExpr, VariableDeclarationExpr}
import com.github.javaparser.ast.stmt.TryStmt
import com.mylocal.tooling.LintFinding

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

object TransactionContractRules:
  val scanTransactionCommitRequired: RuleScan = (context, fileIndex, _) =>
    fileIndex.compilationUnit.findAll(classOf[TryStmt]).asScala.toSeq.flatMap { tryStmt =>
      transactionVariables(tryStmt).collect {
        case transactionVariable if !hasCommitCall(tryStmt, transactionVariable.getNameAsString) =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(transactionVariable),
            rule = "transaction-commit-required",
            message =
              s"transaction resource '${transactionVariable.getNameAsString}' from beginTransaction() is missing ${transactionVariable.getNameAsString}.commit() in the try body"
          )
      }
    }

  val transactionCommitRequiredApplicable: JavaLintContext => Boolean = context =>
    isProductionJavaOrFixturePath(context.displayPath)

  private def isBeginTransactionCall(expression: Expression): Boolean =
    unwrapExpression(expression) match
      case methodCallExpr: MethodCallExpr =>
        methodCallExpr.getNameAsString == "beginTransaction" && methodCallExpr.getArguments.isEmpty
      case _ =>
        false

  private def transactionVariables(tryStmt: TryStmt): Seq[VariableDeclarator] =
    tryStmt.getResources.asScala.toSeq.flatMap {
      case variableDeclarationExpr: VariableDeclarationExpr =>
        variableDeclarationExpr.getVariables.asScala.toSeq.filter(variable =>
          variable.getInitializer.toScala.exists(isBeginTransactionCall)
        )
      case _ =>
        Nil
    }

  private def hasCommitCall(tryStmt: TryStmt, variableName: String): Boolean =
    tryStmt.getTryBlock.findAll(classOf[MethodCallExpr]).asScala.exists { methodCallExpr =>
      methodCallExpr.getNameAsString == "commit" && directReceiverName(methodCallExpr).contains(variableName)
    }
end TransactionContractRules
