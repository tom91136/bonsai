package net.kurobako.bonsai.plugin

import munit.FunSuite

class RegexDigitsSuite extends FunSuite {
  private def bounded(pattern: String, group: Int, maxDigits: Int, expected: Boolean): Unit =
    assertEquals(
      RegexDigits.bounded(pattern, group, maxDigits),
      expected,
      s"$pattern, group $group, at most $maxDigits digits"
    )

  test("a group of a bounded run of digits is bounded") {
    bounded("(\\d)", 1, 1, true)
    bounded("(\\d\\d)", 1, 2, true)
    bounded("(\\d\\d)", 1, 1, false)
    bounded("(1[0-9])", 1, 2, true)
    bounded("([0-9]{2,3})", 1, 3, true)
    bounded("([0-9]{2,3})", 1, 2, false)
    bounded("(\\d{2,4})", 1, 4, true)
    bounded("(\\d{2,4})", 1, 3, false)
    bounded("(\\d{2})", 1, 1, false)
    bounded("(\\d{19})", 1, 18, false)
    bounded("(\\d{25})", 1, 18, false)
    bounded("(\\d{10000001})", 1, 18, false)
  }

  test("a group is bounded on its own run, not on the whole match") {
    bounded("((\\d))", 2, 1, true)
    bounded("(\\d)(\\d)", 2, 1, true)
    bounded("(\\d{2})+", 1, 2, true)
    bounded("(\\d){2,}", 1, 1, true)
  }

  test("alternation takes the widest range of its branches") {
    bounded("(\\d{2}|\\d{4})", 1, 4, true)
    bounded("(\\d{2}|\\d{4})", 1, 3, false)
    bounded("(\\d|\\d\\d)", 1, 2, true)
    bounded("(\\d|\\d\\d)", 1, 1, false)
    bounded("(\\d|)", 1, 2, false)
    bounded("(a|\\d)", 1, 1, false)
  }

  test("a quantified group is bounded only when the group always matches") {
    bounded("(\\d)?", 1, 1, false)
    bounded("(\\d)*", 1, 1, false)
    bounded("(\\d)+", 1, 1, true)
    bounded("(\\d)?(\\d)", 2, 1, true)
    bounded("(\\d)*(\\d)", 2, 1, true)
    bounded("(\\d){0,2}", 1, 2, false)
    bounded("(\\d){0,2}(\\d)", 2, 1, true)
    bounded("(\\d)??", 1, 1, false)
    bounded("(\\d)*?", 1, 1, false)
    bounded("(\\d)+?", 1, 1, true)
    bounded("(\\d){2}?", 1, 2, true)
    bounded("(\\d){2}+", 1, 2, true)
  }

  test("non-capturing groups, lookarounds and named groups do not add digits") {
    bounded("(?:x)(\\d)", 1, 1, true)
    bounded("(?>x)(\\d)", 1, 1, true)
    bounded("(?=x)(\\d)", 1, 1, true)
    bounded("(?!x)(\\d)", 1, 1, true)
    bounded("(?<=x)(\\d)", 1, 1, true)
    bounded("(?<!x)(\\d)", 1, 1, true)
    bounded("(?<name>\\d)", 1, 1, true)
    bounded("^(\\d)$", 1, 1, true)
  }

  test("inline flags change what the rest of the pattern matches") {
    bounded("(?i)(\\d)", 1, 1, true)
    bounded("(?i:(\\d))", 1, 1, true)
    bounded("(?x: (\\d) )", 1, 1, true)
    bounded("(?-i)(\\d)", 1, 1, true)
    bounded("(?u)(\\d)", 1, 1, true)
    bounded("(?d)(\\d)", 1, 1, true)
    bounded("(?U)(\\d)", 1, 1, false)
    bounded("(?U)([0-9])", 1, 1, true)
    bounded("(?q)(\\d)", 1, 1, false)
    bounded("(?P<n>\\d)", 1, 1, false)
  }

  test("whitespace and comments are skipped under the comments flag") {
    bounded("(?x)(\\d) # trailing", 1, 1, true)
    bounded("(?x) # leading\n(\\d)", 1, 1, true)
    bounded("(?x)\t( \\d )", 1, 1, true)
  }

  test("escapes consume their own characters and leave the group alone") {
    bounded("\\Q(\\E(\\d)", 1, 1, true)
    bounded("\\Q((", 1, 1, false)
    bounded("\\p{L}(\\d)", 1, 1, true)
    bounded("\\pL(\\d)", 1, 1, true)
    bounded("\\P{L}(\\d)", 1, 1, true)
    bounded("\\p{L(\\d)", 1, 1, false)
    bounded("\\x{41}(\\d)", 1, 1, true)
    bounded("\\x41(\\d)", 1, 1, true)
    bounded("\\u0041(\\d)", 1, 1, true)
    bounded("\\cA(\\d)", 1, 1, true)
    bounded("\\012(\\d)", 1, 1, true)
    bounded("\\w(\\d)", 1, 1, true)
    bounded("\\b(\\d)", 1, 1, true)
    bounded("(?<n>\\d)\\k<n>", 1, 1, true)
    bounded("(a)\\1(\\d)", 2, 1, true)
  }

  test("character classes count as digits only when every item is one") {
    bounded("[a-z](\\d)", 1, 1, true)
    bounded("[^a](\\d)", 1, 1, true)
    bounded("[]a](\\d)", 1, 1, true)
    bounded("[a&&b](\\d)", 1, 1, true)
    bounded("[[a][b]](\\d)", 1, 1, true)
    bounded("[a-[b]](\\d)", 1, 1, true)
    bounded("[!-\\]](\\d)", 1, 1, true)
    bounded("[\\Q]a\\E](\\d)", 1, 1, true)
    bounded("[\\d](\\d)", 1, 1, true)
    bounded("[\\p{L}](\\d)", 1, 1, true)
    bounded("[\\x41](\\d)", 1, 1, true)
    bounded("[\\u0041](\\d)", 1, 1, true)
    bounded("[\\cA](\\d)", 1, 1, true)
    bounded("[\\012](\\d)", 1, 1, true)
    bounded("[.](\\d)", 1, 1, true)
    bounded("([\\d]{2})", 1, 2, true)
    bounded("([0-9]{2})", 1, 2, true)
    bounded("([0-9])", 1, 1, true)
    bounded("([^0-9])", 1, 1, false)
    bounded("([a-z])", 1, 1, false)
  }

  test("invalid patterns and unclosed constructs are not bounded") {
    bounded("*(\\d)", 1, 1, false)
    bounded("?(\\d)", 1, 1, false)
    bounded("+(\\d)", 1, 1, false)
    bounded("(\\d", 1, 1, false)
    bounded("(\\d)\\", 1, 1, false)
    bounded("(\\d+){x}", 1, 1, false)
    bounded("(\\d+){", 1, 1, false)
    bounded("(\\d+){2x}", 1, 1, false)
    bounded("(?#)(\\d*)", 1, 1, false)
    bounded("(?#", 1, 1, false)
    bounded("(", 1, 1, false)
    bounded("(?", 1, 1, false)
    bounded("(?<", 1, 1, false)
    bounded("[\\](\\d)", 1, 1, false)
    bounded("[\\", 1, 1, false)
    bounded("[a(\\d)", 1, 1, false)
  }
}
