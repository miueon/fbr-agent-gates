package com.mylocal.errorprone

import fbrgates.rules.{EngineId, KeyCapability, KeyComponent, SemanticIdentity}
import kyo.{Absent, Maybe, Present}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap

object ErrorProneSemanticKey:

  val placementRuleId: String = "no-misplaced-owned-exception"
  val errorCodeRuleId: String = "no-owned-exception-without-errorcode"

  val placementCheckName: String = "NO_MISPLACED_OWNED_EXCEPTION"
  val errorCodeCheckName: String = "NO_OWNED_EXCEPTION_WITHOUT_ERRORCODE"

  private val imperativeLoopsRuleId: String = "NO_IMPERATIVE_FOR_LOOPS"

  val capability: Map[(EngineId, String), KeyCapability] = Map(
    (EngineId.ErrorProne, placementRuleId) -> KeyCapability.Stable,
    (EngineId.ErrorProne, errorCodeRuleId) -> KeyCapability.Stable
  )

  // Owned-exception records are appended by the checkers in tree-visitation order while a
  // module group compiles (the map is cleared at each group start in ErrorProneLocal);
  // diagnostics of that group are rendered afterwards in collector order, so the head of
  // each (source, check) queue is the resolved type for the next diagnostic of that check.
  private val recordedExceptionTypes = new ConcurrentHashMap[(String, String), java.util.ArrayDeque[String]]()

  def clearRecordedExceptionTypes(): Unit =
    recordedExceptionTypes.synchronized {
      val _ = recordedExceptionTypes.clear()
    }

  def recordExceptionType(sourcePath: String, checkName: String, qualifiedTypeName: String): Unit =
    if sourcePath.nonEmpty && qualifiedTypeName.trim.nonEmpty && !qualifiedTypeName.contains("<") then
      val key = (sourcePath.replace('\\', '/'), checkName)
      recordedExceptionTypes.synchronized {
        val queue = Maybe(recordedExceptionTypes.get(key)) match
          case Present(existing) => existing
          case Absent =>
            val created = new java.util.ArrayDeque[String]()
            val _       = recordedExceptionTypes.put(key, created)
            created
        val _ = queue.addLast(qualifiedTypeName)
      }

  def exceptionIdentityFor(
      ruleId: String,
      modulePath: String,
      source: Path
  ): Maybe[SemanticIdentity] =
    obligationFor(ruleId) match
      case Absent => Absent
      case Present(obligation) =>
        if modulePath.trim.isEmpty then Absent
        else
          val checkName = if ruleId == placementRuleId then placementCheckName else errorCodeCheckName
          val key       = (normalizeSourcePath(source), checkName)
          val recorded =
            recordedExceptionTypes.synchronized {
              Maybe(recordedExceptionTypes.get(key)).flatMap(queue => Maybe(queue.pollFirst()))
            }
          recorded match
            case Present(qualified) if qualified.trim.nonEmpty =>
              Present(
                SemanticIdentity(
                  EngineId.ErrorProne,
                  ruleId,
                  modulePath,
                  List(KeyComponent("type", qualified), KeyComponent("obligation", obligation))
                )
              )
            case _ => Absent

  private def obligationFor(ruleId: String): Maybe[String] =
    if ruleId == placementRuleId then Present("placement")
    else if ruleId == errorCodeRuleId then Present("errorcode")
    else Absent

  private def normalizeSourcePath(source: Path): String =
    source.toAbsolutePath.normalize.toString.replace('\\', '/')

  private val methodPattern = "^\\s*(?:[\\w<>\\[\\],.?\\s]+?)\\s+(\\w+)\\s*\\([^)]*\\)\\s*\\{".r

  def identityFor(
      ruleId: String,
      modulePath: String,
      source: Path,
      targetLine: Int
  ): Maybe[SemanticIdentity] =
    if ruleId != imperativeLoopsRuleId || modulePath.trim.isEmpty then Absent
    else
      val text =
        try new String(Files.readAllBytes(source), StandardCharsets.UTF_8)
        catch case _: Throwable => ""
      val lines                          = text.split("\n", -1).toList
      var ordinal                        = 0
      var enclosing: Maybe[String]       = Absent
      var found: Maybe[SemanticIdentity] = Absent
      lines.zipWithIndex.foreach { case (lineText, index) =>
        val lineNumber = index + 1
        methodPattern.findFirstMatchIn(lineText).foreach { m =>
          enclosing = Present(m.group(1))
        }
        if lineNumber == targetLine && lineText.contains("for (") then
          ordinal += 1
          found = Present(
            SemanticIdentity(
              EngineId.ErrorProne,
              ruleId,
              modulePath,
              List(
                KeyComponent("method", enclosing.getOrElse("anonymous")),
                KeyComponent("ordinal", ordinal.toString),
                KeyComponent("source", source.getFileName.toString)
              )
            )
          )
        else if lineText.contains("for (") then ordinal += 1
      }
      found
end ErrorProneSemanticKey
