package com.mylocal.linter

import com.github.javaparser.ast.`type`.ClassOrInterfaceType
import com.github.javaparser.ast.body.{FieldDeclaration, MethodDeclaration}
import com.github.javaparser.ast.expr.*
import com.github.javaparser.ast.stmt.ExpressionStmt
import com.github.javaparser.ast.{CompilationUnit, Node}
import com.mylocal.tooling.LintFinding

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

object CoreContractRules:
  private def rule(id: String, message: String)(sites: CompilationUnit => Seq[Node]): JavaLintRule =
    JavaLintRule(
      id = id,
      description = message,
      phase = JavaLintPhase.SyntaxOnly,
      needs = Set.empty,
      applicable = context => isProductionJavaNonTestOrFixturePath(context.displayPath),
      scan = (context, index, _) =>
        sites(index.compilationUnit).map(n => LintFinding(context.displayPath, lineOf(n), id, message))
    )

  private def wire(t: Node, cu: CompilationUnit): Boolean =
    val foreign =
      cu.getImports.asScala.exists(i => i.getNameAsString.endsWith(".Result") && i.getNameAsString != "type.Result")
    t.findAll(classOf[ClassOrInterfaceType]).asScala.exists { tpe =>
      val name = tpe.getNameWithScope
      name == "type.Result" || (name == "Result" && !foreign && tpe.getTypeArguments.toScala.exists(_.size == 2))
    }

  val resultWire = rule("no-result-on-wire", "Eliminate Result before binding a wire field or endpoint signature.") {
    cu =>
      val fields = cu.findAll(classOf[FieldDeclaration]).asScala.filter { f =>
        f.getAnnotations.asScala
          .exists(a => Set("Property", "QueryParam", "Column", "MongoField").contains(a.getName.getIdentifier)) &&
        f.getVariables.asScala.exists(v => wire(v.getType, cu))
      }
      val endpoints = cu.findAll(classOf[MethodDeclaration]).asScala.filter { m =>
        m.getAnnotations.asScala
          .exists(a => Set("GET", "POST", "PUT", "PATCH", "DELETE").contains(a.getName.getIdentifier)) &&
        (wire(m.getType, cu) || m.getParameters.asScala.exists(p => wire(p.getType, cu)))
      }
      fields.toList ++ endpoints.toList
  }

  val unpack =
    rule("no-manual-result-unpacking", "Use Result or Validation folds rather than unpacking branches by hand.") { cu =>
      cu.findAll(classOf[InstanceOfExpr]).asScala.toList.filter { test =>
        test.getType.isClassOrInterfaceType &&
        Set("Result.Success", "Result.Failure", "Validation.Invalid").contains(
          test.getType.asClassOrInterfaceType.getNameWithScope.stripPrefix("type.")
        ) && test.getPattern.toScala
          .exists(_.isTypePatternExpr) && test.findAncestor(classOf[MethodDeclaration]).toScala.exists { m =>
          val binding = test.getPattern.get.asTypePatternExpr.getNameAsString
          m.findAll(classOf[MethodCallExpr])
            .asScala
            .exists(call =>
              Set("value", "error", "errors").contains(call.getNameAsString) &&
                call.getScope.toScala.exists(s => s.isNameExpr && s.asNameExpr.getNameAsString == binding)
            ) || m
            .findAll(classOf[CastExpr])
            .asScala
            .exists(c =>
              c.getExpression == test.getExpression && c.getType.isClassOrInterfaceType &&
                c.getType.asClassOrInterfaceType.getNameWithScope.stripPrefix("type.") == "Result.Success"
            )
        }
      }
    }

  val sentinel =
    rule("no-validation-present-sentinel", "Express presence directly without a discarded present token.") { cu =>
      cu.findAll(classOf[MethodCallExpr]).asScala.toList.filter { call =>
        val args = call.getArguments.asScala.toList
        Set("map2", "map3").contains(call.getNameAsString) && args.lastOption.exists {
          case lambda: LambdaExpr if lambda.getParameters.size == args.size =>
            args.init.zip(lambda.getParameters.asScala.drop(1)).exists { (arg, parameter) =>
              arg.findAll(classOf[ConditionalExpr]).asScala.exists { c =>
                c.getThenExpr.isStringLiteralExpr && c.getThenExpr.asStringLiteralExpr.asString == "present" &&
                c.getElseExpr.isNullLiteralExpr
              } && !lambda.getBody
                .findAll(classOf[NameExpr])
                .asScala
                .exists(_.getNameAsString == parameter.getNameAsString)
            }
          case _ => false
        }
      }
    }

  val identitySwitch =
    rule("no-identity-switch", "Every switch arm returns the selector. Preserve null rejection when simplifying.") {
      cu =>
        cu.findAll(classOf[SwitchExpr]).asScala.toList.filter { sw =>
          sw.getSelector.isNameExpr && sw.getEntries.size > 1 && sw.getEntries.asScala.forall { entry =>
            entry.getGuard.isEmpty && entry.getStatements.size == 1 && (entry.getStatements.get(0) match
              case e: ExpressionStmt => e.getExpression == sw.getSelector
              case _                 => false)
          }
        }
    }
end CoreContractRules
