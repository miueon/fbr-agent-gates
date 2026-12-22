package com.mylocal.linter

import com.github.javaparser.ast.Node
import com.github.javaparser.ast.expr.{Expression, MethodCallExpr}
import com.mylocal.tooling.LintFinding

import scala.jdk.OptionConverters.*

final case class StreamMethodCallAnalysis(
    call: MethodCallExpr,
    isStreamCall: Boolean,
    isAdjacentMap: Boolean,
    isAdjacentFilter: Boolean,
    isOutermostMapOrFilter: Boolean,
    contiguousMapFilterStageCount: Int,
    isCollectorsToListCollect: Boolean
)

def looksLikeStreamType(typeName: String): Boolean =
  typeName.startsWith("java.util.stream.") || typeName.contains("java.util.stream.")

def isMapOrFilterCall(call: MethodCallExpr): Boolean =
  call.getNameAsString == "map" || call.getNameAsString == "filter"

def parentMapOrFilterCall(call: MethodCallExpr): Option[MethodCallExpr] =
  call.getParentNode.toScala.collect {
    case parentCall: MethodCallExpr if isMapOrFilterCall(parentCall) && parentCall.getScope.toScala.contains(call) =>
      parentCall
  }

def contiguousMapFilterStageCount(call: MethodCallExpr): Int =
  Iterator
    .iterate(Option(call))(
      _.flatMap(_.getScope.toScala.collect {
        case nestedCall: MethodCallExpr if isMapOrFilterCall(nestedCall) => nestedCall
      })
    )
    .takeWhile(_.nonEmpty)
    .size

def streamRootText(call: MethodCallExpr): Option[String] =
  call.getScope.toScala.map {
    case nestedCall: MethodCallExpr => streamRootText(nestedCall).getOrElse(nestedCall.toString)
    case other                      => other.toString
  }

def isCollectorsToListCall(expression: Expression): Boolean =
  expression match
    case methodCall: MethodCallExpr =>
      methodCall.getNameAsString == "toList" &&
      methodCall.getScope.toScala.exists(scope =>
        scope.toString == "Collectors" || scope.toString.endsWith(".Collectors")
      )
    case _ =>
      false

val streamRelevantMethodNames = Set("map", "filter", "collect")

object StreamCompositionRules:
  val scanAdjacentStreamMap: RuleScan = (context, _, semanticMemoOpt) =>
    semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
      case analysis if analysis.isAdjacentMap =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(analysis.call),
          rule = "no-adjacent-stream-map",
          message = "Collapse adjacent Stream.map stages into one transform when the combined lambda stays readable"
        )
    })

  val scanAdjacentStreamFilter: RuleScan = (context, _, semanticMemoOpt) =>
    semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
      case analysis if analysis.isAdjacentFilter =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(analysis.call),
          rule = "no-adjacent-stream-filter",
          message = "Collapse adjacent Stream.filter stages into one predicate when the merged condition stays readable"
        )
    })

  val scanMultiStageStreamMapFilter: RuleScan = (context, _, semanticMemoOpt) =>
    semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
      case analysis
          if isMapOrFilterCall(analysis.call) &&
            analysis.isOutermostMapOrFilter &&
            analysis.contiguousMapFilterStageCount >= 3 &&
            analysis.isStreamCall =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(analysis.call),
          rule = "no-multi-stage-stream-map-filter",
          message =
            "Collapse 3+ consecutive Stream map/filter stages into a simpler pipeline, even if that means a fatter lambda when readability stays reasonable"
        )
    })

  val scanCollectorsToList: RuleScan = (context, _, semanticMemoOpt) =>
    semanticMemoOpt.toSeq.flatMap(_.streamMethodCallAnalyses.collect {
      case analysis if analysis.isCollectorsToListCollect =>
        LintFinding(
          file = context.displayPath,
          line = lineOf(analysis.call),
          rule = "NO_COLLECTORS_TO_LIST",
          message = "Prefer Stream.toList() over collect(Collectors.toList())"
        )
    })
end StreamCompositionRules
