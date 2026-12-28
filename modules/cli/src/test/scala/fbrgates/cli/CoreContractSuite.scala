package fbrgates.cli

import com.github.javaparser.{JavaParser, ParserConfiguration}
import com.mylocal.linter.*
import com.mylocal.tooling.{ModuleSourceRoots, RepoModule}
import kyo.Absent

import java.nio.file.Paths

class CoreContractSuite extends munit.FunSuite:
  private def hits(rule: JavaLintRule, body: String, imports: String = ""): Int =
    val parser = new JavaParser(
      new ParserConfiguration().setLanguageLevel(ParserConfiguration.LanguageLevel.BLEEDING_EDGE)
    )
    val parsed = parser.parse(s"$imports class Example { $body }")
    assert(parsed.isSuccessful, parsed.getProblems.toString)
    val root = Paths.get(".")
    val path = "backend/shop-service/src/main/java/app/shop/Example.java"
    val context =
      JavaLintContext(root, path, root.resolve(path), RepoModule(":shop", root, ModuleSourceRoots(Nil, Nil)))
    val index = JavaLintFileIndex(parsed.getResult.get, Nil, Nil, Nil, Nil, Nil, "")
    assert(rule.applicable(context))
    assert(!rule.applicable(context.copy(displayPath = path.replace("/main/", "/test/"))))
    rule.scan(context, index, Absent).size

  test("wire signatures include nested Result but internal methods are allowed"):
    assertEquals(
      hits(CoreContractRules.resultWire, "@Property List<Result<E,T>> x; @POST Result<E,T> f(){return x;}"),
      2
    )
    assertEquals(hits(CoreContractRules.resultWire, "Result<E,T> f(){return x;}"), 0)
    assertEquals(hits(CoreContractRules.resultWire, "@Property Result<E,T> x;", "import vendor.Result;"), 0)

  test("manual unpacking needs payload extraction"):
    assertEquals(
      hits(CoreContractRules.unpack, "Object f(){return x instanceof type.Result.Success<E,T> s ? s.value() : null;}"),
      1
    )
    assertEquals(
      hits(
        CoreContractRules.unpack,
        "Object f(){if(x instanceof type.Validation.Invalid<E> i) return i.errors(); return x;}"
      ),
      1
    )
    assertEquals(hits(CoreContractRules.unpack, "boolean f(){return x instanceof Result.Success s;}"), 0)

  test("presence token must be discarded in the corresponding position"):
    assertEquals(
      hits(CoreContractRules.sentinel, """Object f(){return a.map2(check(t!=null?"present":null), (x,y)->x);}"""),
      1
    )
    assertEquals(
      hits(CoreContractRules.sentinel, """Object f(){return a.map3(check(t!=null?"present":null), b, (x,y,z)->y);}"""),
      0
    )

  test("only identical unguarded switch results"):
    assertEquals(
      hits(CoreContractRules.identitySwitch, """String f(String s){return switch(s){case "A" -> s; default -> s;};}"""),
      1
    )
    assertEquals(
      hits(
        CoreContractRules.identitySwitch,
        """String f(String s){return switch(s){case "A" -> "B"; default -> s;};}"""
      ),
      0
    )
end CoreContractSuite
