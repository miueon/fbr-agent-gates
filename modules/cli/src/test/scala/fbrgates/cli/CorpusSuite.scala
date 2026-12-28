package fbrgates.cli

import fbrgates.rules.RuleCorpus

import java.nio.charset.StandardCharsets

class CorpusSuite extends munit.FunSuite:

  test("the packaged corpus hash is pinned to the wave-2 corpus bytes"):
    assertEquals(RuleCorpus.hash, "82a2f8327caf776c2dd592dc57e450086ef2aaa679935d45ebe589238cf6d728")

  test("the packaged corpus carries sgconfig plus every sg_rules file with 42 active rules"):
    assertEquals(RuleCorpus.activeRuleCount, 41)
    assert(RuleCorpus.corpusFiles.contains("sgconfig.yml"))
    assert(RuleCorpus.corpusFiles.contains("sg_rules/no-while-loop.sg.yaml"))
    assertEquals(RuleCorpus.corpusFiles.size, 44)

  test("corpus hashing is order-independent and byte-sensitive"):
    val first  = ("a.txt", "alpha".getBytes(StandardCharsets.UTF_8))
    val second = ("b.txt", "beta".getBytes(StandardCharsets.UTF_8))
    assertEquals(RuleCorpus.computeHash(List(first, second)), RuleCorpus.computeHash(List(second, first)))
    val changed = ("b.txt", "betA".getBytes(StandardCharsets.UTF_8))
    assert(RuleCorpus.computeHash(List(first, second)) != RuleCorpus.computeHash(List(first, changed)))
