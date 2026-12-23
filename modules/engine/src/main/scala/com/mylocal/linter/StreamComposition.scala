package com.mylocal.linter
import com.github.javaparser.ast.Node
import com.github.javaparser.ast.expr.{Expression, MethodCallExpr}
import com.mylocal.tooling.LintFinding
import kyo.Maybe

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

def parentMapOrFilterCall(call: MethodCallExpr): Maybe[MethodCallExpr] =
  call.getParentNode.toMaybe.collect {
    case parentCall: MethodCallExpr if isMapOrFilterCall(parentCall) && parentCall.getScope.toMaybe.contains(call) =>
      parentCall
  }

def contiguousMapFilterStageCount(call: MethodCallExpr): Int =
  Iterator
    .iterate(Maybe(call))(
      _.flatMap(_.getScope.toMaybe.collect {
        case nestedCall: MethodCallExpr if isMapOrFilterCall(nestedCall) => nestedCall
      })
    )
    .takeWhile(_.nonEmpty)
    .size

def streamRootText(call: MethodCallExpr): Maybe[String] =
  call.getScope.toMaybe.map {
    case nestedCall: MethodCallExpr => streamRootText(nestedCall).getOrElse(nestedCall.toString)
    case other                      => other.toString
  }

def isCollectorsToListCall(expression: Expression): Boolean =
  expression match
    case methodCall: MethodCallExpr =>
      methodCall.getNameAsString == "toList" &&
      methodCall.getScope.toMaybe.exists(scope =>
        scope.toString == "Collectors" || scope.toString.endsWith(".Collectors")
      )
    case _ =>
      false

val streamRelevantMethodNames = Set("map", "filter", "collect")

private def looksLikeStreamCall(memo: JavaLintSemanticMemo, call: MethodCallExpr): Boolean =
  memo.resolvedMethodOwner(call).exists(looksLikeStreamType) ||
    maybeFromOptional(call.getScope).exists(scope => memo.typeDescription(scope).exists(looksLikeStreamType)) ||
    call.toString.contains(".stream()") ||
    streamRootText(call).exists(rootText =>
      rootText.contains(".stream(") ||
        rootText.matches(""".*\bStream\.(of|concat|iterate|generate|empty)\s*\(.*""")
    )

// stream-stage derivation owned here; resolution probes stay memoized per file in JavaLintSemanticMemo
def streamMethodCallAnalyses(
    memo: JavaLintSemanticMemo,
    fileIndex: JavaLintFileIndex
): Seq[StreamMethodCallAnalysis] =
  fileIndex.methodCalls.collect {
    case call if streamRelevantMethodNames.contains(call.getNameAsString) =>
      val isStream        = looksLikeStreamCall(memo, call)
      val scopeMethodCall = maybeFromOptional(call.getScope).collect { case innerCall: MethodCallExpr => innerCall }
      StreamMethodCallAnalysis(
        call = call,
        isStreamCall = isStream,
        isAdjacentMap = call.getNameAsString == "map" && scopeMethodCall.exists(_.getNameAsString == "map") && isStream,
        isAdjacentFilter =
          call.getNameAsString == "filter" && scopeMethodCall.exists(_.getNameAsString == "filter") && isStream,
        isOutermostMapOrFilter = isMapOrFilterCall(call) && parentMapOrFilterCall(call).isEmpty,
        contiguousMapFilterStageCount =
          Maybe.when(isMapOrFilterCall(call))(contiguousMapFilterStageCount(call)).getOrElse(0),
        isCollectorsToListCollect = call.getNameAsString == "collect" &&
          call.getArguments.size() == 1 &&
          isCollectorsToListCall(call.getArgument(0)) &&
          isStream
      )
  }

object StreamCompositionRules:
  val scanAdjacentStreamMap: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap(memo =>
      streamMethodCallAnalyses(memo, fileIndex).collect {
        case analysis if analysis.isAdjacentMap =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "no-adjacent-stream-map",
            message = "Collapse adjacent Stream.map stages into one transform when the combined lambda stays readable"
          )
      }
    )

  val scanAdjacentStreamFilter: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap(memo =>
      streamMethodCallAnalyses(memo, fileIndex).collect {
        case analysis if analysis.isAdjacentFilter =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "no-adjacent-stream-filter",
            message =
              "Collapse adjacent Stream.filter stages into one predicate when the merged condition stays readable"
          )
      }
    )

  val scanMultiStageStreamMapFilter: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap(memo =>
      streamMethodCallAnalyses(memo, fileIndex).collect {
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
      }
    )

  val scanCollectorsToList: RuleScan = (context, fileIndex, semanticMemoOpt) =>
    semanticMemoOpt.toChunk.flatMap(memo =>
      streamMethodCallAnalyses(memo, fileIndex).collect {
        case analysis if analysis.isCollectorsToListCollect =>
          LintFinding(
            file = context.displayPath,
            line = lineOf(analysis.call),
            rule = "NO_COLLECTORS_TO_LIST",
            message = "Prefer Stream.toList() over collect(Collectors.toList())"
          )
      }
    )
end StreamCompositionRules
