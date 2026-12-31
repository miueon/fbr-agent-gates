package fbrgates.cli

import fbrgates.rules.{EngineId, Severity}
import kyo.{Absent, Present, Result}

import java.nio.file.{Files, Path}

class ProjectPolicySuite extends munit.FunSuite:

  private def withRoot[A](body: Path => A): A =
    val root = Files.createTempDirectory("fbrgates-policy-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
      finally stream.close()

  test("missing file resolves packaged defaults and empty object behaves as missing"):
    withRoot { root =>
      val missing = ProjectPolicy.resolve(root)
      assert(missing.isSuccess)
      val plan = missing.getOrElse(fail("resolve must succeed"))
      assertEquals(plan.configFile, Absent)
      assertEquals(plan.rules.size, 144)
      assertEquals(plan.rules((EngineId.AstGrep, "no-boolean-flag-state")).severity, Severity.Error)
      Files.writeString(root.resolve(".fbr-gates.json"), "{}")
      val empty = ProjectPolicy.resolve(root).getOrElse(fail("resolve must succeed"))
      assertEquals(empty.rules, plan.rules)
    }

  test("discovery finds the repository root config from a nested subdirectory"):
    withRoot { root =>
      val nested = root.resolve("a/b/c")
      Files.createDirectories(nested)
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"severity\":\"warning\"}}}}"
      )
      val plan = ProjectPolicy.resolve(nested).getOrElse(fail("resolve must succeed"))
      assertEquals(plan.configFile, Present(root.resolve(".fbr-gates.json")))
      assertEquals(plan.rules((EngineId.AstGrep, "no-boolean-flag-state")).severity, Severity.Warning)
    }

  test("same-name twins resolve independently per engine"):
    withRoot { root =>
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"severity\":\"info\"}},\"error-prone\":{\"no-boolean-flag-state\":{\"enabled\":false}}}}"
      )
      val plan = ProjectPolicy.resolve(root).getOrElse(fail("resolve must succeed"))
      assertEquals(plan.rules((EngineId.AstGrep, "no-boolean-flag-state")).severity, Severity.Info)
      assertEquals(plan.rules((EngineId.AstGrep, "no-boolean-flag-state")).isEnabled, true)
      assertEquals(plan.rules((EngineId.ErrorProne, "no-boolean-flag-state")).isEnabled, false)
      assertEquals(
        ProjectPolicy.selectionFor(plan, EngineId.ErrorProne, "no-boolean-flag-state"),
        RuleSelection.Disabled
      )
      assertEquals(
        ProjectPolicy.intersectSelection(plan, EngineId.ErrorProne, Set("no-boolean-flag-state")),
        Set.empty[String]
      )
    }

  test("include and exclude arrays replace packaged defaults as units"):
    withRoot { root =>
      Files.writeString(
        root.resolve(".fbr-gates.json"),
        "{\"rules\":{\"java-lint\":{\"NO_SYSTEM_OUT\":{\"include\":[\"a/**\",\"b/**\"],\"exclude\":[\"c/**\"]}}}}"
      )
      val plan = ProjectPolicy.resolve(root).getOrElse(fail("resolve must succeed"))
      val rule = plan.rules((EngineId.JavaLint, "NO_SYSTEM_OUT"))
      assertEquals(rule.include, List("a/**", "b/**"))
      assertEquals(rule.exclude, List("c/**"))
    }

  test("invalid configs fail before selection naming file and key"):
    val cases = List(
      (
        "duplicate",
        "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"severity\":\"warning\",\"severity\":\"error\"}}}}",
        "rules.ast-grep.no-boolean-flag-state.severity"
      ),
      ("unknown-engine", "{\"rules\":{\"bogus-engine\":{\"x\":{\"severity\":\"error\"}}}}", "rules.bogus-engine"),
      (
        "unknown-rule",
        "{\"rules\":{\"ast-grep\":{\"no-such-rule-xyz\":{\"severity\":\"error\"}}}}",
        "rules.ast-grep.no-such-rule-xyz"
      ),
      ("bad-severity", "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"severity\":\"bogus\"}}}}", "severity"),
      (
        "bad-glob",
        "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"include\":[\"../escape/**\"]}}}}",
        "include"
      ),
      ("unsupported", "{\"rules\":{\"ast-grep\":{\"no-boolean-flag-state\":{\"bogusOption\":true}}}}", "bogusOption")
    )
    cases.foreach { case (name, text, keyHint) =>
      withRoot { root =>
        val file = root.resolve(".fbr-gates.json")
        Files.writeString(file, text)
        ProjectPolicy.resolve(root) match
          case Result.Failure(error) =>
            assert(error.file == file, name)
            assert(error.key.contains(keyHint), s"$name key ${error.key} should contain $keyHint")
            assert(error.render.contains(file.toString), name)
          case Result.Success(_) => fail(s"$name must be rejected")
      }
    }
end ProjectPolicySuite
