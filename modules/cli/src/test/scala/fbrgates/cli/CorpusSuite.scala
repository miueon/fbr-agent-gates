package fbrgates.cli

import fbrgates.rules.RuleCorpus

import java.nio.charset.StandardCharsets

class CorpusSuite extends munit.FunSuite:

  test("the packaged corpus hash is pinned to the wave-2 corpus bytes"):
    assertEquals(RuleCorpus.hash, "5dc3eb40c294f4693f970781a108ab34e99cd66b9f1f1bcf4c749ac6fcb4a51b")

  test("the packaged corpus carries sgconfig plus every sg_rules file with 40 active rules"):
    assertEquals(RuleCorpus.activeRuleCount, 40)
    assert(RuleCorpus.corpusFiles.contains("sgconfig.yml"))
    assert(RuleCorpus.corpusFiles.contains("sg_rules/no-while-loop.sg.yaml"))
    assertEquals(RuleCorpus.corpusFiles.size, 43)

  test("corpus hashing is order-independent and byte-sensitive"):
    val first  = ("a.txt", "alpha".getBytes(StandardCharsets.UTF_8))
    val second = ("b.txt", "beta".getBytes(StandardCharsets.UTF_8))
    assertEquals(RuleCorpus.computeHash(List(first, second)), RuleCorpus.computeHash(List(second, first)))
    val changed = ("b.txt", "betA".getBytes(StandardCharsets.UTF_8))
    assert(RuleCorpus.computeHash(List(first, second)) != RuleCorpus.computeHash(List(first, changed)))
