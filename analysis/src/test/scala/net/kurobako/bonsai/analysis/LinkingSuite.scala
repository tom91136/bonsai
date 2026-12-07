package net.kurobako.bonsai.analysis

import net.kurobako.bonsai.analysis.ClassFiles.*
import net.kurobako.bonsai.testing.*
import scala.collection.mutable

class LinkingSuite extends AnalysisSuite {

  private val check = Reference("lib/Check", "check", "()I")

  private class Counted(source: ClassSource, visited: mutable.ArrayBuffer[Reference])
      extends ClassWorld(source.bytes(_)) {
    override def method(reference: Reference): Option[Method] = {
      if (reference == check) visited += reference
      super.method(reference)
    }
  }

  test("the tests of a build with two read groups and a platform twin are walked once") {
    Scratch.using("bonsai-") { directory =>
      val shared = Seq("A.scala" -> "package lib\nobject A { def one: Int = 1 }")
      val core   = compile(directory.resolve("core"), shared, Vector.empty)
      val tests  = compile(
        directory.resolve("tests"),
        Seq("Check.scala" -> "package lib\nclass Check { def check(): Int = A.one }"),
        Vector(core)
      )
      val other =
        compile(directory.resolve("other"), Seq("C.scala" -> "object C { def two: Int = lib.A.one }"), Vector(core))
      val own  = Seq("Own.scala" -> "object Own { def go: Int = lib.A.one }")
      val twin = Output("coreJs", Output.Scope.Main, compile(directory.resolve("coreJs"), shared ++ own, Vector.empty))
      val leading  = Vector(twin, Output("core", Output.Scope.Main, core), Output("core", Output.Scope.Test, tests))
      val group    = Output("other", Output.Scope.Main, other)
      val outputs  = leading :+ group
      val manifest = Manifest(
        outputs,
        scoped(outputs.map(_.module -> classpath).toMap),
        Set.empty,
        sources = Vector(
          Output("core", Output.Scope.Main, directory.resolve("core/A.scala")),
          Output("core", Output.Scope.Test, directory.resolve("tests/Check.scala")),
          Output("other", Output.Scope.Main, directory.resolve("other/C.scala")),
          Output("coreJs", Output.Scope.Main, directory.resolve("coreJs/A.scala")),
          Output("coreJs", Output.Scope.Main, directory.resolve("coreJs/Own.scala"))
        ),
        platforms = Set("coreJs"),
        jdk = targetJdk
      )
      val visited  = mutable.ArrayBuffer.empty[Reference]
      val settings =
        Extraction.Settings(Vector.empty, Set.empty, Vector.empty, Vector.empty, Vector.empty, Parallel.sequential)
      val result = Extraction.readDivided(
        manifest,
        settings,
        (_, _, _) => Right(Clashes.Divided(Vector(leading.toSet, Set(group)), Vector.empty)),
        Counted(_, visited)
      ).fold(errors => fail(errors.mkString("\n")), identity)
      assertEquals(result.problems, Vector.empty)
      assertEquals(visited.toVector, Vector(check))
    }
  }
}
