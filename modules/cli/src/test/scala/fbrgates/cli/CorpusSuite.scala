package fbrgates.cli

import fbrgates.rules.RuleCorpus

import java.nio.charset.StandardCharsets

class CorpusSuite extends munit.FunSuite:

  test("the packaged corpus hash is pinned to the wave-2 corpus bytes"):
    assertEquals(RuleCorpus.hash, "2f81367e85a9570a53985aa4a63032c3d9b5fa1e0a125208e7112b6cb8d26661")

  test("the packaged corpus carries sgconfig plus every sg_rules file with 39 active rules"):
    assertEquals(RuleCorpus.activeRuleCount, 39)
    assert(RuleCorpus.corpusFiles.contains("sgconfig.yml"))
    assert(RuleCorpus.corpusFiles.contains("sg_rules/no-while-loop.sg.yaml"))
    assertEquals(RuleCorpus.corpusFiles.size, 42)

  test("corpus hashing is order-independent and byte-sensitive"):
    val first  = ("a.txt", "alpha".getBytes(StandardCharsets.UTF_8))
    val second = ("b.txt", "beta".getBytes(StandardCharsets.UTF_8))
    assertEquals(RuleCorpus.computeHash(List(first, second)), RuleCorpus.computeHash(List(second, first)))
    val changed = ("b.txt", "betA".getBytes(StandardCharsets.UTF_8))
    assert(RuleCorpus.computeHash(List(first, second)) != RuleCorpus.computeHash(List(first, changed)))
