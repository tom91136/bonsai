package net.kurobako.bonsai.analysis

import java.nio.file.Files
import java.nio.file.Path
import net.kurobako.bonsai.java.Model as JavaModel
import net.kurobako.bonsai.testing.*

class PackagePrivateSuite extends AnalysisSuite {

  private val Message = "use plain private, no modifier, or a private namespace instead of package-qualified private"

  private def reported(result: Extraction.Result, tiers: Set[String] = Set.empty): Vector[Finding] =
    Report(
      Report.findings(result, tiers = tiers),
      result.graph.nodes,
      Report.Options(Set.empty, Set.empty, Set.empty, info = false)
    ).view.map(_.finding).filter(_.rule.id == "package-private").toVector

  private def names(found: Vector[Finding]): Vector[String] = found.map(_.detail.takeWhile(_ != ':')).sorted

  private def marked(source: String): Vector[Int] =
    source.linesIterator.zipWithIndex.collect {
      case (line, index) if line.endsWith("// reported") => index + 1
    }.toVector

  private def modules(
      main: Seq[(String, String)],
      test: Seq[(String, String)],
      java: Seq[(String, String)] = Nil,
      downstreamTest: Seq[(String, String)] = Nil
  ): Extraction.Result =
    Scratch.using("bonsai-") { directory =>
      def module(root: String, name: String, scope: Output.Scope, files: Seq[(String, String)], extra: Vector[Path]) = {
        val classes = compile(directory.resolve(root), files, extra)
        Output(name, scope, classes) ->
          files.map((file, _) => Output(name, scope, directory.resolve(root).resolve(file)))
      }
      val (lib, libSources)     = module("lib", "lib", Output.Scope.Main, main, Vector.empty)
      val (checks, testSources) = module("lib-test", "lib", Output.Scope.Test, test, Vector(lib.path))
      val (app, appSources)     = module("app-test", "app", Output.Scope.Test, downstreamTest, Vector(lib.path))
      write(directory.resolve("java"), java)
      val foreign = Option.when(java.nonEmpty) {
        val classes = Files.createDirectories(directory.resolve("java-classes"))
        val model   = directory.resolve("java-model.tsv")
        val files   = java.map((name, _) => directory.resolve("java").resolve(name))
        JavaModel.write(javac(files, classes, classpath :+ lib.path), model)
        Output("lib", Output.Scope.Main, classes) -> Output("lib", Output.Scope.Main, model)
      }
      val outputs  = Vector(lib, checks, app) ++ foreign.map(_._1)
      val manifest = Manifest(
        outputs,
        scoped(Map("lib" -> classpath, "app" -> classpath)),
        Set.empty,
        sources = (libSources ++ testSources ++ appSources).toVector,
        models = foreign.map(_._2).toVector,
        jdk = targetJdk,
        dependencies = Map("app" -> Set("lib"))
      )
      val result = Extraction.read(manifest).fold(errors => fail(errors.mkString("\n")), identity)
      assertEquals(result.problems, Vector.empty)
      result
    }

  private val Declarations =
    """package fix.visibility {
      |  private[visibility] class PackageClass // reported
      |  private[fix] object AncestorObject // reported
      |
      |  class Constructor private[visibility] () // reported
      |
      |  class Auxiliary(value: Int) {
      |    private[visibility] def this() = this(0) // reported
      |  }
      |  class Parameter(private[visibility] val value: Int) // reported
      |  class PrivateConstructor private ()
      |
      |  object Members {
      |    private[visibility] val value = 1 // reported
      |    private[fix] def method: Int = value // reported
      |    private[visibility] type Alias = Int // reported
      |    private[visibility] var changing = 1 // reported
      |    private[visibility] def overloaded(x: Int): Int = x // reported
      |    private[visibility] def overloaded(x: String): String = x // reported
      |
      |    @scala.annotation.publicInBinary
      |    private[visibility] def binaryVisible: Int = 1 // reported
      |
      |    @SuppressWarnings(Array("bonsai:package-private"))
      |    @scala.annotation.publicInBinary
      |    private[visibility] def macroBoundary: Int = 1
      |
      |    private val local = 1
      |    def publicValue: Int = local
      |    protected[visibility] def protectedValue: Int = local
      |  }
      |
      |  private object Namespace {
      |    def value: Int = 1
      |  }
      |
      |  object Owner {
      |    private[Owner] class Nested
      |    class Constructed private[Owner] ()
      |    object Child {
      |      private[Owner] val value = 1
      |    }
      |  }
      |
      |  // An enclosing object may have the same spelling as the package.
      |  object visibility {
      |    private[visibility] val value = 1
      |  }
      |
      |  private[visibility] case class Data(field: Int) // reported
      |  private[visibility] enum Choice { // reported
      |    case First, Second
      |  }
      |  private[visibility] given Ordering[Data] with { // reported
      |    def compare(left: Data, right: Data): Int = 0
      |  }
      |}
      |
      |// Package names need not start with a lowercase letter.
      |package fix.Uppercase {
      |  private[Uppercase] class PackageClass // reported
      |}
      |""".stripMargin

  private val TopLevel =
    """package fix.toplevel
      |
      |private[toplevel] def shared: Int = 1 // reported
      |private[toplevel] class Written // reported
      |@deprecated("old") private [toplevel] object Old // reported
      |private def own: Int = 2
      |private class Own
      |private object Quiet
      |def open: Int = own
      |""".stripMargin

  test("package-qualified private is reported on every kind of declaration") {
    val found                 = reported(extract(Seq("Visibility.scala" -> Declarations, "TopLevel.scala" -> TopLevel)))
    def lines(source: String) = found.filter(_.node.source.endsWith(source)).map(_.node.line).sorted

    assertEquals(lines("Visibility.scala"), marked(Declarations))
    assertEquals(lines("TopLevel.scala"), marked(TopLevel))
    assert(found.forall(_.level == Finding.Level.Warning), found.mkString("\n"))
    assert(found.forall(_.rule.fatal), found.mkString("\n"))
    assert(found.exists(_.detail == s"Members.value: $Message"), found.mkString("\n"))
    assert(found.exists(_.detail == s"the constructor of Constructor: $Message"), found.mkString("\n"))
  }

  test("a qualifier naming a tier is allowed, and one naming a package below it is not") {
    val source =
      """package org.tiers.isa.example {
        |  private[isa] object IsaTier
        |  private[tiers] object RootTier
        |  class TierMembers private[isa] () {
        |    private[tiers] def value: Int = 1
        |  }
        |  private[example] object Own // reported
        |}
        |""".stripMargin
    val found = reported(extract(Seq("Tiers.scala" -> source)), Set("org.tiers", "org.tiers.isa"))

    assertEquals(found.map(_.node.line), marked(source))
  }

  private val Subject =
    """package fix.visibility
      |
      |object Subject {
      |  private[visibility] def tested: Int   = 1
      |  private[visibility] def shared: Int   = 2
      |  private[visibility] def unshared: Int = 3
      |  private[visibility] def both: Int     = 4
      |  val own                               = unshared + both
      |}
      |class Built private[visibility] (val size: Int)
      |private[visibility] class Named
      |final case class Token private[visibility] (text: String)
      |final case class Probe private[visibility] (text: String)
      |final case class Row(private[visibility] val id: Int)
      |abstract class Hook {
      |  private[visibility] def run(): Int
      |}
      |abstract class Step {
      |  private[visibility] def take(): Int
      |}
      |""".stripMargin

  private val Check =
    """package fix.visibility
      |
      |class SubjectCheck extends Hook {
      |  private[visibility] def run(): Int = Subject.tested + Subject.shared + Subject.both + new Built(1).size
      |  def named(value: Named): String    = value.toString + Probe("a") + Row(1).id
      |}
      |""".stripMargin

  private val App =
    """package fix.visibility
      |
      |object App extends Step {
      |  private[visibility] def take(): Int = Subject.shared
      |  def token: Token                    = Token("a")
      |  def id(row: Row): Int               = row match { case Row(id) => id }
      |  def main(args: Array[String]): Unit = println(take() + token.text + id(Row(2)))
      |}
      |""".stripMargin

  test("a member that only the tests of its module call from outside its file is left alone") {
    val found = reported(extract(Seq("Subject.scala" -> Subject, "App.scala" -> App), Seq("Check.scala" -> Check)))
    assertEquals(
      names(found),
      Vector(
        "App.take",
        "Row.id",
        "Step.take",
        "Subject.shared",
        "Subject.unshared",
        "SubjectCheck.run",
        "the constructor of Token"
      )
    )
  }

  private val Lone =
    """package fix.visibility
      |
      |object Subject {
      |  private[visibility] def tested: Int = 1
      |}
      |""".stripMargin

  private val Calls =
    """package fix.visibility
      |
      |class SubjectCheck {
      |  def check: Int = Subject.tested
      |}
      |""".stripMargin

  test("a call from the tests of another module does not excuse package-qualified private") {
    val own = modules(Seq("Subject.scala" -> Lone), Seq("Check.scala" -> Calls))
    assertEquals(names(reported(own)), Vector.empty)

    val downstream = modules(
      Seq("Subject.scala" -> Lone),
      Seq("Check.scala"   -> Calls),
      downstreamTest = Seq("Downstream.scala" -> Calls.replace("SubjectCheck", "DownstreamCheck"))
    )
    assertEquals(names(reported(downstream)), Vector("Subject.tested"))
  }

  test("a call from Java main code does not excuse package-qualified private") {
    val caller =
      """package fix.visibility;
        |
        |public class Caller {
        |  public static int call() {
        |    return Subject.tested();
        |  }
        |}
        |""".stripMargin
    val found = modules(
      Seq("Subject.scala" -> Lone),
      Seq("Check.scala"   -> Calls),
      java = Seq("fix/visibility/Caller.java" -> caller)
    )
    assertEquals(names(reported(found)), Vector("Subject.tested"))
  }

  test("a use of a package-private object from Java main code does not excuse it") {
    val hidden =
      """package fix.visibility
        |
        |private[visibility] object Hidden {
        |  def value: Int = 1
        |}
        |""".stripMargin
    val checks =
      """package fix.visibility
        |
        |class HiddenCheck {
        |  def check: Int = Hidden.value
        |}
        |""".stripMargin
    val caller =
      """package fix.visibility;
        |
        |public class Caller {
        |  public static int call() {
        |    return Hidden.value();
        |  }
        |}
        |""".stripMargin
    val sources = Seq("Hidden.scala" -> hidden)
    val tests   = Seq("Check.scala" -> checks)

    assertEquals(names(reported(modules(sources, tests))), Vector.empty)
    assertEquals(
      names(reported(modules(sources, tests, java = Seq("fix/visibility/Caller.java" -> caller)))),
      Vector("visibility.Hidden")
    )
  }

  test("a call from a platform twin's own sources does not excuse package-qualified private") {
    val platform =
      """package fix.visibility
        |
        |object Platform {
        |  def call: Int = Subject.tested
        |}
        |""".stripMargin
    val sources = Seq("Subject.scala" -> Lone)
    val checks  = Seq("Check.scala" -> Calls)

    assertEquals(names(reported(extract(sources, checks, twins = Seq(Nil)))), Vector.empty)
    assertEquals(
      names(reported(extract(sources, checks, twins = Seq(Seq("Platform.scala" -> platform))))),
      Vector("Subject.tested")
    )
  }
}
