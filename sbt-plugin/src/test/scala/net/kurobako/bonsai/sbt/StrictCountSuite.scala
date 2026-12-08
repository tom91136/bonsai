package net.kurobako.bonsai.sbt

import sbt.util.Level
import xsbti.Severity
import xsbti.compile.CompileProgress

class StrictCountSuite extends munit.FunSuite {

  private val fatal = Set("acyclic", "boolean-argument")

  private def finding(
      message: String,
      line: Int = 1,
      column: Int = 1,
      file: String = "/p/A.scala",
      severity: Severity = Severity.Warn
  ): StrictCount.Finding = StrictCount.Finding(file, line, column, severity, message)

  test("a compiler warning counts when its check is fatal and not kept a warning") {
    val findings = Seq(
      finding(message = "Cyclic source dependency [bonsai:acyclic]"),
      finding(message = "Boolean literal [bonsai:boolean-argument]"),
      finding(message = "Boolean literal [bonsai:boolean-argument]"),
      finding(message = "A note [bonsai:echoed-note]"),
      finding(message = "an unrelated warning")
    )
    assertEquals(StrictCount.compiler(findings, fatal, Set.empty).size, 3)
    assertEquals(StrictCount.compiler(findings, fatal, Set("acyclic")).size, 2)
    assertEquals(StrictCount.compiler(Nil, fatal, Set.empty), Nil)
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
    assertEquals(StrictCount.scalafix(output, Set.empty).size, 4)
    assertEquals(StrictCount.scalafix(output, Set("DisableSyntax.var")).size, 3)
    assertEquals(StrictCount.scalafix(output, Set("ForbiddenAPIs", "BannedSyntax.final-class")).size, 2)
    assertEquals(StrictCount.scalafix(Nil, Set.empty), Nil)
  }

  test("a pending rewrite counts once, and not again when a lint of its file counts") {
    val diff = Seq("[error] --- /p/Pending.scala", "[error] +++ <expected fix>", "[error] -case class A(val b: Int)")
    val lint = "[warn] /p/Pending.scala:3:20: warning: [RedundantCaseClassVal.redundant-case-class-val] redundant"
    assertEquals(StrictCount.counts(Nil, StrictCount.scalafix(diff, Set.empty), 0).scalafix, 1)
    assertEquals(StrictCount.counts(Nil, StrictCount.scalafix(lint +: diff, Set.empty), 0).scalafix, 1)
    assertEquals(
      StrictCount.counts(Nil, StrictCount.scalafix(lint +: diff, Set("RedundantCaseClassVal")), 0).scalafix,
      1
    )
  }

  test("a source compiled once per platform counts its findings once") {
    val warning = finding(message = "Cyclic source dependency [bonsai:acyclic]")
    val lint    = finding(column = 11, message = "[DisableSyntax.var] mutable state should be avoided")
    assertEquals(StrictCount.counts(Seq(warning, warning), Seq(lint, lint), 0), StrictCount.Counts(1, 1, 0))
    assertEquals(StrictCount.counts(Nil, Nil, 3), StrictCount.Counts(0, 0, 3))
  }

  test("a stored finding counts once, and only a file the run compiled is left out of the listing") {
    val warning = finding(line = 3, column = 22, message = "Cyclic source dependency [bonsai:acyclic]")
    val note    =
      finding(line = 4, column = 62, file = "/p/B.scala", message = "A failure conflated [bonsai:conflated-failure]")
    assertEquals(StrictCount.unreported(Seq(warning, warning, note), Set(warning.file)), Seq(note))
    assertEquals(StrictCount.unreported(Seq(warning, note), Set(warning.file, note.file)), Nil)
    assertEquals(StrictCount.unreported(Nil, Set.empty), Nil)
  }

  test("the progress records each source the compiler starts, once") {
    StrictCount.reset()
    val delegate = new CompileProgress {
      override def startUnit(phase: String, unitPath: String): Unit = ()
    }
    val progress = StrictCount.progress(delegate)
    progress.startUnit("typer", "/p/A.scala")
    progress.startUnit("typer", "/p/A.scala")
    progress.startUnit("typer", "/p/B.scala")
    assertEquals(StrictCount.compiledFiles(), Set("/p/A.scala", "/p/B.scala"))
    assertEquals(StrictCount.compiled.size, 2)
    StrictCount.reset()
    assertEquals(StrictCount.compiledFiles(), Set.empty[String])
  }

  test("a finding is listed in the form the compiler prints a problem") {
    assertEquals(
      StrictCount.render(finding(line = 3, column = 22, message = "Cyclic [bonsai:acyclic]")),
      "/p/A.scala:3:22: warning: Cyclic [bonsai:acyclic]"
    )
    assertEquals(
      StrictCount.render(finding(severity = Severity.Info, message = "A note [bonsai:echoed-note]")),
      "/p/A.scala:1:1: info: A note [bonsai:echoed-note]"
    )
  }

  test("a finding is logged at the level of its severity") {
    assertEquals(StrictCount.level(Severity.Info), Level.Info)
    assertEquals(StrictCount.level(Severity.Warn), Level.Warn)
    assertEquals(StrictCount.level(Severity.Error), Level.Error)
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
