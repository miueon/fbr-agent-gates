package com.mylocal.errorprone

import fbrgates.rules.{EngineId, KeyCapability, KeyComponent, SemanticIdentity}
import kyo.{Absent, Maybe, Present}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object ErrorProneSemanticKey:

  val capability: Map[(EngineId, String), KeyCapability] =
    Map((EngineId.ErrorProne, "NO_IMPERATIVE_FOR_LOOPS") -> KeyCapability.Stable)

  private val methodPattern = "^\\s*(?:[\\w<>\\[\\],.?\\s]+?)\\s+(\\w+)\\s*\\([^)]*\\)\\s*\\{".r

  def identityFor(
      ruleId: String,
      modulePath: String,
      source: Path,
      targetLine: Int
  ): Maybe[SemanticIdentity] =
    if ruleId != "NO_IMPERATIVE_FOR_LOOPS" || modulePath.trim.isEmpty then Absent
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
