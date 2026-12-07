package net.kurobako.bonsai.sbt

class StrictCountSuite extends munit.FunSuite {

  private val fatal = Set("acyclic", "boolean-argument")

  test("a compiler warning counts when its check is fatal and not kept a warning") {
    val messages = Seq(
      "Cyclic source dependency [bonsai:acyclic]",
      "Boolean literal [bonsai:boolean-argument]",
      "Boolean literal [bonsai:boolean-argument]",
      "A note [bonsai:echoed-note]",
      "an unrelated warning"
    )
    assertEquals(StrictCount.compiler(messages, fatal, Set.empty), 3)
    assertEquals(StrictCount.compiler(messages, fatal, Set("acyclic")), 2)
    assertEquals(StrictCount.compiler(Nil, fatal, Set.empty), 0)
  }

  test("a lint of scalafix counts unless it is kept a warning, by its rule or its id") {
    val output = Seq(
      "[info] Running scalafix on 4 Scala sources",
      "[warn] /p/Counter.scala:4:11: warning: [DisableSyntax.var] mutable state should be avoided",
      "[warn]   private var count = 0",
      "[warn] /p/Counter.scala:3:1: warning: [BannedSyntax.final-class] remove final from the class declaration",
      "[warn] /p/Main.scala:4:49: warning: [ForbiddenAPIs] do not block",
      "\u001B[0m[\u001B[0m\u001B[33mwarn\u001B[0m] /p/A.scala:1:1: warning: [PatternShadow] shadowed"
    )
    assertEquals(StrictCount.scalafix(output, Set.empty), 4)
    assertEquals(StrictCount.scalafix(output, Set("DisableSyntax.var")), 3)
    assertEquals(StrictCount.scalafix(output, Set("ForbiddenAPIs", "BannedSyntax.final-class")), 2)
    assertEquals(StrictCount.scalafix(Nil, Set.empty), 0)
  }

  test("a pending rewrite counts once, and not again when a lint of its file counts") {
    val diff = Seq("[error] --- /p/Pending.scala", "[error] +++ <expected fix>", "[error] -case class A(val b: Int)")
    val lint = "[warn] /p/Pending.scala:3:20: warning: [RedundantCaseClassVal.redundant-case-class-val] redundant"
    assertEquals(StrictCount.scalafix(diff, Set.empty), 1)
    assertEquals(StrictCount.scalafix(lint +: diff, Set.empty), 1)
    assertEquals(StrictCount.scalafix(lint +: diff, Set("RedundantCaseClassVal")), 1)
  }

  test("the analysis count is the number its closing line gives, whatever prefix the log adds") {
    val output = Seq(
      "[error] bonsai: relaxed mode, 183 of 184 analysis rules active",
      "[info] warning\tunused\thandwritten\tm\tdemo.Left\tsrc/Left.scala:3\tunreachable\t5f319f00d2",
      "[error] bonsai: analysis findings that fail in strict mode: 4"
    )
    assertEquals(StrictCount.analysis(output), 4)
    assertEquals(StrictCount.analysis(output.init), 0)
    assertEquals(StrictCount.analysis(Nil), 0)
  }

  test("the closing line gives the total and each tool's share") {
    assertEquals(
      StrictCount.line(StrictCount.Counts(compiler = 2, scalafix = 1, analysis = 4)),
      "bonsai: findings strict mode would have failed on: 7 (2 compiler plugin, 1 scalafix, 4 analysis)"
    )
    assertEquals(
      StrictCount.line(StrictCount.Counts(compiler = 0, scalafix = 0, analysis = 0)),
      "bonsai: findings strict mode would have failed on: 0 (0 compiler plugin, 0 scalafix, 0 analysis)"
    )
  }
}
