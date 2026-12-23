package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Maybe, Present}

class AstGrepJsonSuite extends munit.FunSuite:

  private val sampleLine =
    """{"text":"while (true) { }","range":{"byteOffset":{"start":38,"end":54},"start":{"line":3,"column":4},"end":{"line":3,"column":20}},"file":"src/A.java","ruleId":"no-while-loop","severity":"warning","message":"While loop detected. Stream-first: prefer a Stream encoding.\n    Second paragraph.","labels":[]}"""

  test("an ast-grep JSON stream line maps to a finding with 1-based line and span"):
    val finding = AstGrepFinding.parseLine(sampleLine, "ast-grep@0.45.3")
    assertEquals(
      finding,
      Present(
        Finding(
          file = "src/A.java",
          line = 4,
          span = Present(SourceSpan(4, 5, 4, 21)),
          rule = "no-while-loop",
          severity = Severity.Warning,
          engine = EngineId.AstGrep,
          message = "While loop detected. Stream-first: prefer a Stream encoding.\n    Second paragraph.",
          witness = "ast-grep@0.45.3"
        )
      )
    )

  test("human rendering follows the Target DX shape with the first message sentence"):
    val finding = AstGrepFinding.parseLine(sampleLine, "ast-grep@0.45.3").get
    assertEquals(
      ReportRender.human(finding),
      "src/A.java:4: no-while-loop (warning, ast-grep) While loop detected."
    )

  test("json rendering keeps stable field order on one physical line"):
    val finding = AstGrepFinding.parseLine(sampleLine, "ast-grep@0.45.3").get
    val json    = ReportRender.json(finding)
    assert(
      json.startsWith(
        """{"file":"src/A.java","line":4,"rule":"no-while-loop","severity":"warning","engine":"ast-grep","message":"""
      )
    )
    assert(json.contains(""""span":{"startLine":4,"startColumn":5,"endLine":4,"endColumn":21}"""))
    assert(json.endsWith(""","witness":"ast-grep@0.45.3"}"""), s"actual json: $json")
    assert(!json.contains("\n"))
    assert(json.contains("\\n"))

  test("malformed stream lines and lines without a rule id do not become findings"):
    assertEquals(AstGrepFinding.parseLine("""{"file":""", "witness"), Absent)
    assertEquals(AstGrepFinding.parseLine("""{"file":"src/A.java","severity":"error"}""", "witness"), Absent)
end AstGrepJsonSuite
