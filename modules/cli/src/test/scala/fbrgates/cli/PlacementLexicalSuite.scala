package fbrgates.cli

import com.mylocal.linter.{NestedTypeDeclarationSite, PlacementRepoIndex}

import java.nio.file.{Files, Path}
import scala.collection.mutable

class PlacementLexicalSuite extends munit.FunSuite:

  private val createdRoots = mutable.ArrayBuffer.empty[Path]

  override def afterEach(context: munit.AfterEach): Unit =
    createdRoots.foreach { root =>
      val paths  = mutable.ArrayBuffer.empty[Path]
      val stream = Files.walk(root)
      try stream.forEach(path => paths += path)
      finally stream.close()
      paths.reverse.foreach(Files.deleteIfExists(_))
    }
    createdRoots.clear()

  private def loadIndex(source: String): (PlacementRepoIndex, Path, Path) =
    val root = Files.createTempDirectory("placement-lexical-")
    createdRoots += root
    val file = root.resolve(modulePath)
    val _    = Files.createDirectories(file.getParent)
    val _    = Files.writeString(file, source)
    (PlacementRepoIndex.load(root), root, file)

  private def sitesNamed(index: PlacementRepoIndex, file: Path, name: String): Vector[NestedTypeDeclarationSite] =
    index.nestedDeclarationsIn(file).filter(_.simpleName == name).toVector

  private val modulePath    = "backend/demo/src/main/java/Sample.java"
  private val declaringPath = "backend/demo/src/main/java/Declaring.java"

  test("comments, strings and text blocks contribute no identifiers"):
    val facts = PlacementRepoIndex.tokenize(
      Seq(
        "class Outer {",
        "  // class FakeLine { bind(FakeLine.class) OnlyInComment }",
        "  /* enum FakeBlock { A, B, C } bind(FakeBlock.class) OnlyInBlockComment */",
        "  String a = \"bind(FakeStr.class) OnlyInString\";",
        "  String t = \"\"\"",
        "    bind(FakeText.class) OnlyInTextBlock",
        "    \"\"\";",
        "  int x;",
        "}"
      ).mkString("\n")
    )
    assert(facts.isLexicallyComplete)
    assertEquals(facts.identifiers, Set("Outer", "String", "a", "t", "x"))

  test("fake nested heads and binds inside comments produce no sites or bind targets"):
    val source = Seq(
      "class Outer {",
      "  // class FakeLine { bind(FakeLine.class) }",
      "  /* enum FakeBlock { A, B, C } */",
      "  void m() { bind(Real.class); }",
      "}"
    ).mkString("\n")
    val (index, root, file) = loadIndex(source)
    assertEquals(index.nestedDeclarationsIn(file).map(_.simpleName).toSet, Set.empty)
    assert(index.isBindTarget("Real", root.resolve(declaringPath)))
    assert(!index.isBindTarget("FakeLine", root.resolve(declaringPath)))
    assert(!index.isBindTarget("FakeBlock", root.resolve(declaringPath)))

  test("nested declaration after a text block keeps its true line"):
    val source = Seq(
      "class Outer {",
      "  String t = \"\"\"",
      "    some text block content",
      "    \"\"\";",
      "  enum Inner {",
      "    A, B, C",
      "  }",
      "}"
    ).mkString("\n")
    val (index, _, file) = loadIndex(source)
    val sites            = sitesNamed(index, file, "Inner")
    assertEquals(sites.size, 1)
    assertEquals(sites.head.line, 5)
    assertEquals(sites.head.nestedDepth, 1)
    assert(sites.head.meetsNoiseFloor)

  test("only unqualified simple-name bind forms bind; qualified forms bind nothing"):
    val generic = "Ggg" + "<String>"
    val source = Seq(
      "class Outer {",
      "  void m() {",
      "    bind(Aaa.class);",
      "    this.bind(Bbb.class);",
      "    other.bind(Ccc.class);",
      "    bind(com.foo.Ddd.class);",
      "    bind(new Eee());",
      "    bind(new com.foo.Fff());",
      s"    bind(new $generic());",
      "    bind(Hhh.class, new Iii());",
      "  }",
      "  java.lang.Object m2() { return bind(Jjj.class); }",
      "}"
    ).mkString("\n")
    val (index, root, _) = loadIndex(source)
    val declaring        = root.resolve(declaringPath)
    assertEquals(
      Vector("Aaa", "Eee", "Ggg", "Hhh", "Jjj").filter(name => index.isBindTarget(name, declaring)),
      Vector("Aaa", "Eee", "Ggg", "Hhh", "Jjj")
    )
    assertEquals(
      Vector("Bbb", "Ccc", "Ddd", "Fff", "Iii", "com").filter(name => index.isBindTarget(name, declaring)),
      Vector.empty
    )

  test("enum entries are counted past constant class bodies and call arguments"):
    val withBody = Seq(
      "class Outer {",
      "  enum E {",
      "    A { void m() { int x = 1; } },",
      "    B,",
      "    C",
      "  }",
      "  enum F {",
      "    A, B",
      "  }",
      "  enum H {",
      "    A(new java.util.HashMap<String, Integer>()),",
      "    B,",
      "    C",
      "  }",
      "}"
    ).mkString("\n")
    val (index, _, file) = loadIndex(withBody)
    assertEquals(sitesNamed(index, file, "E").map(_.meetsNoiseFloor), Vector(true))
    assertEquals(sitesNamed(index, file, "F").map(_.meetsNoiseFloor), Vector(false))
    assertEquals(sitesNamed(index, file, "H").map(_.meetsNoiseFloor), Vector(true))

  test("duplicate identity is boundary-preserving while identical bodies still match"):
    val plusSource                         = "class Outer { class Inner { int m() { return a + +b; } } }"
    val incrementSource                    = "class Outer { class Inner { int m() { return a++ + b; } } }"
    val (plusIndex, _, plusFile)           = loadIndex(plusSource)
    val (incrementIndex, _, incrementFile) = loadIndex(incrementSource)
    val (againIndex, _, againFile)         = loadIndex(plusSource)
    val plus                               = sitesNamed(plusIndex, plusFile, "Inner")
    val increment                          = sitesNamed(incrementIndex, incrementFile, "Inner")
    val again                              = sitesNamed(againIndex, againFile, "Inner")
    assertEquals(plus.size, 1)
    assertEquals(increment.size, 1)
    assertEquals(again.size, 1)
    assert(plus.head.normalizedDeclaration != increment.head.normalizedDeclaration)
    assertEquals(again.head.normalizedDeclaration, plus.head.normalizedDeclaration)

  private def nestedClassWithBody(bodyLines: Seq[String]): String =
    val lines = Seq("class Outer {", "  class Inner {", "    void m() {") ++ bodyLines ++ Seq(
      "    }",
      "  }",
      "}"
    )
    lines.mkString("\n")

  test("noise floor sums effective normalized token lengths independently"):
    val smallBody                  = nestedClassWithBody(Seq.fill(20)("      x += 1;"))
    val (smallIndex, _, smallFile) = loadIndex(smallBody)
    assertEquals(sitesNamed(smallIndex, smallFile, "Inner").map(_.meetsNoiseFloor), Vector(false))
    val longLiteralBody                = nestedClassWithBody(Seq(s"      String s = \"${"a".repeat(200)}\";"))
    val (literalIndex, _, literalFile) = loadIndex(longLiteralBody)
    assertEquals(sitesNamed(literalIndex, literalFile, "Inner").map(_.meetsNoiseFloor), Vector(false))
    val largeBody                  = nestedClassWithBody(Seq.fill(30)("      x += 1;"))
    val (largeIndex, _, largeFile) = loadIndex(largeBody)
    assertEquals(sitesNamed(largeIndex, largeFile, "Inner").map(_.meetsNoiseFloor), Vector(true))

  test("literal-only reflective hints are distinguished from comment-only mentions"):
    val literalFacts = PlacementRepoIndex.tokenize("class C { String s = \"callTarget\"; }")
    assert(literalFacts.hasLiteralMention("callTarget"))
    assert(!literalFacts.hasIdentifier("callTarget"))
    val textBlockFacts = PlacementRepoIndex.tokenize(
      Seq("class C {", "  String s = \"\"\"", "    callTarget", "    \"\"\";", "}").mkString("\n")
    )
    assert(textBlockFacts.hasLiteralMention("callTarget"))
    assert(!textBlockFacts.hasIdentifier("callTarget"))
    val commentFacts = PlacementRepoIndex.tokenize("// callTarget\n/* callTarget */\nclass C {}")
    assert(!commentFacts.hasLiteralMention("callTarget"))
    assert(!commentFacts.hasIdentifier("callTarget"))
    assert(commentFacts.isLexicallyComplete)
    val codeFacts = PlacementRepoIndex.tokenize("class C { void callTarget() {} }")
    assert(codeFacts.hasIdentifier("callTarget"))
    val substringFacts = PlacementRepoIndex.tokenize("class C { String s = \"callTargetExtra\"; }")
    assert(!substringFacts.hasLiteralMention("callTarget"))

  test("unicode escapes are preprocessed including identifier positions"):
    val identifierEscape = "\\" + "u0061bc"
    val facts            = PlacementRepoIndex.tokenize(s"class C { void m() { int $identifierEscape = 1; } }")
    assert(facts.isLexicallyComplete)
    assert(facts.identifiers.contains("abc"))

  test("lexical errors retain the valid token prefix and mark facts incomplete"):
    val facts = PlacementRepoIndex.tokenize("class C { String s = \"oops\nint after = 1; }")
    assert(!facts.isLexicallyComplete)
    assert(facts.identifiers.contains("C"))
    assert(facts.identifiers.contains("String"))
    assert(facts.identifiers.contains("s"))
    assert(!facts.identifiers.contains("after"))

  test("a nested site completed before a lexical error is retained"):
    val source = Seq(
      "class Outer {",
      "  enum Inner { A, B, C }",
      "  String s = \"unterminated",
      "}"
    ).mkString("\n")
    val (index, _, file) = loadIndex(source)
    val sites            = sitesNamed(index, file, "Inner")
    assertEquals(sites.size, 1)
    assertEquals(sites.head.nestedDepth, 1)
    assertEquals(sites.head.line, 2)
    assert(sites.head.meetsNoiseFloor)

  test("local class depth is brace depth and comment braces do not corrupt depth"):
    val source = Seq(
      "class Outer {",
      "  void m() {",
      "    class Local { int x; }",
      "  }",
      "  int div(int a, int b) { return a / b; } // }",
      "  enum After { A, B, C }",
      "}"
    ).mkString("\n")
    val (index, _, file) = loadIndex(source)
    assertEquals(sitesNamed(index, file, "Local").map(_.nestedDepth), Vector(2))
    val after = sitesNamed(index, file, "After")
    assertEquals(after.map(_.nestedDepth), Vector(1))
    assertEquals(after.map(_.line), Vector(6))
end PlacementLexicalSuite
