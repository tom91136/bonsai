package net.kurobako.bonsai.analysis

import net.kurobako.bonsai.java.*

class SmellsSuite extends AnalysisSuite {
  private def findings(sources: (String, String)*): Vector[Finding] = {
    val result = extract(sources)
    Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
  }

  test("the public API of a library is not judged by the callers in its own build") {
    val result = extract(
      Seq(
        "Api.scala" ->
          """package lib
            |trait Store { def get: Int }
            |class Memory extends Store { def get = 1 }
            |sealed trait Closed
            |final class Only extends Closed
            |case class Options(submit: Boolean, cache: Option[String], label: Option[String])
            |object Client {
            |  def fetch[F](mode: Boolean, retries: Int = 3): Int = retries
            |  def save(): Int = 1
            |}
            |private[lib] object Internal { def run(flag: Boolean, count: Int): Int = count }
            |object Use {
            |  def run(store: Store, closed: Closed): Unit = {
            |    println(Memory()); println(Only())
            |    println(Options(true, None, Some("a"))); println(Options(true, None, Some("b")))
            |    println(Client.fetch[Int](true)); println(Client.fetch[Int](true))
            |    Client.save(); Client.save()
            |    println(Internal.run(true, 1)); println(Internal.run(true, 2))
            |  }
            |}""".stripMargin
      ),
      libraries = Set("m")
    )
    val judged = Set(
      "constant-argument",
      "flag-argument",
      "ignored-result",
      "fixed-type-parameter",
      "single-implementation",
      "constant-field",
      "exclusive-options",
      "redundant-flag"
    )
    val found = Report.findings(result).collect { case finding if judged(finding.rule.id) => finding.detail }.sorted
    assertEquals(
      found,
      Vector(
        "Internal.run(flag, count).flag is always True across 2 calls",
        "lib.Closed has a single implementation, lib.Only"
      )
    )
  }

  test("parameters passed the same value by every caller are constant") {
    assertFinding(
      findings(
        "Render.scala" -> "object Render { def render(text: String, width: Int): String = text.take(width) }",
        "Main.scala"   -> "object Main { val first = Render.render(\"a\", 80); val second = Render.render(\"b\", 80) }"
      ),
      "constant-argument",
      "Render.render(text, width).width is always 80 across 2 calls"
    )
  }

  test("a parameter of a Scala Native extern member, whose signature C fixes, is no constant argument") {
    val result = extract(
      Seq(
        "Sockets.scala" ->
          """import scala.scalanative.unsafe.*
            |@extern object Sockets { def receive(socket: Int, flags: Int): Int = ??? }
            |object Closing { @extern def shut(socket: Int, how: Int): Int = ??? }
            |object Plain { def send(socket: Int, flags: Int): Int = socket + flags }""".stripMargin,
        "Main.scala" ->
          """object Main {
            |  def run(a: Int, b: Int): Int =
            |    Sockets.receive(a, 0) + Sockets.receive(b, 0) + Closing.shut(a, 2) + Closing.shut(b, 2) +
            |      Plain.send(a, 0) + Plain.send(b, 0)
            |}""".stripMargin
      ),
      dependencies = Seq(
        "scala/scalanative/unsafe/extern.scala" ->
          "package scala.scalanative.unsafe\nclass extern extends scala.annotation.StaticAnnotation"
      )
    )
    assertEquals(
      Smells.findings(result.smells, result.algebra.products, result.graph.nodes).collect {
        case finding if finding.rule == Finding.Rule.ConstantArgument => finding.detail
      },
      Vector("Plain.send(socket, flags).flags is always 0 across 2 calls")
    )
  }

  test("a constant passed to an abstract method with several implementations picks a layout they share") {
    val found = findings(
      "Machines.scala" ->
        """trait Machine { def sample(slot: Int, into: Int): Int }
          |class Execute extends Machine { def sample(slot: Int, into: Int): Int = slot + into }
          |class Render extends Machine { def sample(slot: Int, into: Int): Int = slot - into }
          |trait Single { def read(slot: Int, into: Int): Int }
          |class Only extends Single { def read(slot: Int, into: Int): Int = slot + into }
          |object Main {
          |  def run(machine: Machine, single: Single, other: Int): Int =
          |    machine.sample(other, 56) + machine.sample(other + 1, 56) + single.read(other, 30) + single.read(other + 1, 30)
          |}""".stripMargin
    )
    assertEquals(
      found.collect { case finding if finding.rule == Finding.Rule.ConstantArgument => finding.detail },
      Vector("Single.read(slot, into).into is always 30 across 2 calls")
    )
  }

  test("a constant passed to a method that only one class implements, or a concrete one, is still constant") {
    val methods = Vector(
      method("lib.Api.run", "lib.Api", Vector(field("width"))),
      method("lib.Api.shared", "lib.Api", Vector(field("width"))).copy(shared = true)
    )
    val found = smells(model(
      methods = methods,
      sites = methods.map(_.name -> Vector.fill(2)(site(Algebra.Argument.Number(80)))).toMap
    ))
    assertEquals(found.map(_.detail), Vector("Api.run.width is always 80 across 2 calls"))
  }

  private val Recoding = Seq(
    "Marker.scala" -> "object Marker { val Name: String = \".conversion.yml\"; val Other: String = \".other.yml\" }",
    "Recode.scala" ->
      "object Recode { def transcode(in: String, marker: String, threads: Int): Int = in.length + marker.length + threads }"
  )

  private def recoding(runner: String, tests: Seq[(String, String)] = Nil): Vector[Finding] = {
    val result = extract(Recoding :+ ("Runner.scala" -> runner), test = tests)
    Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
  }

  test("a stable value every call passes is a constant argument") {
    assertFinding(
      recoding(
        "object Runner { def flag(): Boolean = true; def count(): Int = 2; def a: Int = Recode.transcode(\"a\", Marker.Name, 1); def b: Int = Recode.transcode(\"b\", Marker.Name, 2) }"
      ),
      "constant-argument",
      "Recode.transcode(in, marker, threads).marker is always Marker.Name across 2 calls"
    )
  }

  test("different stable values, or values that are not stable, are no constant argument") {
    val found = recoding(
      """object Runner {
        |  def a: Int = Recode.transcode("a", Marker.Name, 1)
        |  def b: Int = Recode.transcode("b", Marker.Other, 2)
        |  def c(marker: String): Int = Recode.transcode("c", marker, 3)
        |}""".stripMargin
    )
    assertNoFinding(found)(_.detail.contains("marker is always"))
  }

  test("a stable value every production call passes is a constant argument that tests may vary") {
    val found = recoding(
      "object Runner { def flag(): Boolean = true; def count(): Int = 2; def a: Int = Recode.transcode(\"a\", Marker.Name, 1); def b: Int = Recode.transcode(\"b\", Marker.Name, 2) }",
      Seq("Check.scala" -> "object Check { val marker = \"x\"; def c: Int = Recode.transcode(\"c\", marker, 3) }")
    )
    assertFinding(
      found,
      "constant-argument",
      "Recode.transcode(in, marker, threads).marker is always Marker.Name across 2 production calls"
    )(
      using Finding.Level.Info
    )
  }

  private val StablePair =
    "object Runner { def a: Int = Recode.transcode(\"a\", Marker.Name, 1); def b: Int = Recode.transcode(\"b\", Marker.Name, 2) }"

  private def productionConstants(tests: String): Vector[String] =
    recoding(StablePair, Seq("Check.scala" -> tests)).filter(_.rule == Finding.Rule.ConstantArgument).map(_.detail)

  test("a constant argument names tests that pass values the analysis cannot read") {
    val found = productionConstants("object Check { def c(marker: String): Int = Recode.transcode(\"c\", marker, 3) }")
    assert(found.exists(_.contains("tests pass values the analysis cannot read")), found.mkString("\n"))
    assert(!found.exists(_.contains("tests pass other values")), found.mkString("\n"))
  }

  test("a constant argument names tests that pass other values") {
    val found = productionConstants("object Check { def c: Int = Recode.transcode(\"c\", Marker.Other, 3) }")
    assert(found.exists(_.endsWith("tests pass other values")), found.mkString("\n"))
  }

  test("a constant argument names tests that pass other or unreadable values") {
    val found = productionConstants(
      "object Check { def c(marker: String): Int = Recode.transcode(\"c\", marker, 3); def d: Int = Recode.transcode(\"d\", Marker.Other, 4) }"
    )
    assert(found.exists(_.endsWith("tests pass other or unreadable values")), found.mkString("\n"))
  }

  private def folded(body: String): Vector[Finding] =
    findings("Tidy.scala" -> s"object Tidy { $body }").filter(_.rule.id == "folded-none")

  test("an option parameter whose only use folds None to a constant has that constant as its default") {
    val found = folded(
      """def plan(root: String, minSize: Option[Long] = None): Long = minSize.fold(50L << 20)(_ + root.length)
        |def limit(floor: Option[Int] = None): Int = floor.getOrElse(2)
        |def label(name: Option[String] = None): String = name.map(_.trim).getOrElse("none")""".stripMargin
    )
    assertFinding(found, "folded-none", "Tidy.plan(root, minSize).minSize", "52428800")(using Finding.Level.Info)
    assertFinding(found, "folded-none", "Tidy.limit(floor).floor", "2")(using Finding.Level.Info)
    assertFinding(found, "folded-none", "Tidy.label(name).name", "\"none\"")(using Finding.Level.Info)
  }

  test("an option parameter that is used otherwise, or folds to something that is no constant, is no default") {
    val bodies = Seq(
      "def f(x: Option[Int] = None): Int = x.getOrElse(2) + x.size",
      "def f(x: Option[Int] = None): Int = if (x.isDefined) x.getOrElse(2) else 0",
      "def f(x: Option[Int] = None): Int = x.fold(1)(_ + 1) + x.getOrElse(2)",
      "def f(x: Option[Int] = None, y: Int = 1): Int = x.getOrElse(y)",
      "def g(x: Option[Int]): Int = x.getOrElse(0); def f(x: Option[Int] = None): Int = g(x)",
      "def f(x: Option[Int]): Int = x.getOrElse(2)",
      "def f(x: Int = 1): Int = Option(x).getOrElse(2)"
    )
    bodies.foreach(body => assertEquals(folded(body), Vector.empty, body))
  }

  test("an option parameter of an exported method is a default to move too") {
    val result = extract(
      Seq("Client.scala" ->
        "package lib\nobject Client { def fetch(timeout: Option[Int] = None): Int = timeout.getOrElse(30) }"),
      libraries = Set("m")
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
    assertFinding(found, "folded-none", "Client.fetch(timeout).timeout", "30")(using Finding.Level.Info)
  }

  test("an overriding option parameter is no default to move") {
    val found = findings(
      "Tidy.scala" ->
        """trait Base { def f(x: Option[Int] = None): Int }
          |object Tidy extends Base { def f(x: Option[Int] = None): Int = x.getOrElse(2) }""".stripMargin
    )
    assertEquals(found.filter(_.rule.id == "folded-none"), Vector.empty)
  }

  test("a string default passed explicitly is redundant") {
    assertFinding(
      findings(
        "Render.scala" -> "object Render { def fill(colour: String = \"red\"): Int = colour.length }",
        "Main.scala"   -> "object Main { val first = Render.fill(\"red\") }"
      ),
      "redundant-default",
      "Render.fill(colour).colour is passed its default \"red\" explicitly at 1 calls"
    )
  }

  test("flags every caller passes as a literal select between methods") {
    assertFinding(
      findings(
        "Draw.scala" ->
          "object Draw { def draw(shape: String, filled: Boolean): String = if (filled) shape else shape.toLowerCase }",
        "Main.scala" -> "object Main { val solid = Draw.draw(\"a\", true); val hollow = Draw.draw(\"b\", false) }"
      ),
      "flag-argument",
      "filled is a literal at all 2 calls (1 true, 1 false)"
    )
  }

  test("a flag argument is reported at the line of the method that takes it") {
    val found = findings(
      "Draw.scala" ->
        """object Draw {
          |  val scale = 2
          |  val offset = 3
          |  def draw(shape: String, filled: Boolean): String = if (filled) shape else shape.toLowerCase
          |}""".stripMargin,
      "Main.scala" -> "object Main { val solid = Draw.draw(\"a\", true); val hollow = Draw.draw(\"b\", false) }"
    )
    assertEquals(
      found.collect { case finding if finding.rule == Finding.Rule.FlagArgument => finding.node.line },
      Vector(4)
    )
  }

  test("a flag tested only inside a lambda in the body is not a choice between methods") {
    val found = findings(
      "Draw.scala" ->
        """object Draw {
          |  def draw(shape: String, filled: Boolean): List[String] =
          |    List(shape).map(text => if (filled) text else text.toLowerCase)
          |}""".stripMargin,
      "Main.scala" -> "object Main { val solid = Draw.draw(\"a\", true); val hollow = Draw.draw(\"b\", false) }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FlagArgument)
  }

  test("a flag a method only forwards to a call is still a choice between methods") {
    val found = findings(
      "Runner.scala" ->
        """object Runner {
          |  def transcode(name: String, recode: Boolean): Int = if (recode) name.length else 0
          |  def run(): Int = {
          |    def rewrite(name: String, recode: Boolean) = transcode(name, recode = recode)
          |    rewrite("a", true) + rewrite("b", false)
          |  }
          |}""".stripMargin
    )
    assertFinding(found, "flag-argument", "rewrite(name, recode).recode is a literal at all 2 calls (1 true, 1 false)")
  }

  test("a flag a method forwards to a library call is not a choice between methods") {
    val found = findings(
      "Shown.scala" ->
        """object Shown {
          |  def show(name: String, loud: Boolean): String = name + String.valueOf(loud)
          |  def run(): String = show("a", true) + show("b", false)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FlagArgument)
  }

  test("a flag a method only passes to a constructor is data the value stores, not a choice between methods") {
    val found = findings(
      "Mesh.scala" ->
        """case class Vertex(x: Int, bgra: Boolean)
          |object Mesh { def uniform(x: Int, bgra: Boolean): Vertex = Vertex(x * 2, bgra) }""".stripMargin,
      "Main.scala" -> "object Main { val bgra = Mesh.uniform(1, true); val rgba = Mesh.uniform(2, false) }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FlagArgument)
  }

  test("an inline method is specialised on the literal flags it is passed, so they select nothing at run time") {
    val found = findings(
      "Draw.scala" ->
        "object Draw { inline def draw(shape: String, filled: Boolean): String = if (filled) shape else shape.toLowerCase }",
      "Main.scala" -> "object Main { val solid = Draw.draw(\"a\", true); val hollow = Draw.draw(\"b\", false) }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FlagArgument)
  }

  test("signatures fixed by a supertype are not blamed for their callers") {
    val found = findings(
      "Shapes.scala" ->
        """trait Shape { def area(scale: Int): Int }
                          |class Square(side: Int) extends Shape { override def area(scale: Int): Int = side * side * scale }""".stripMargin,
      "Main.scala" -> "object Main { val square = Square(2); val areas = List(square.area(1), Square(3).area(1)) }"
    )
    assertNoFinding(found)(_.detail.contains("Square.area"))
  }

  test("results every caller discards are ignored") {
    assertFinding(
      findings(
        "Files.scala" -> "object Files { def write(path: String): Boolean = { println(path); true } }",
        "Main.scala"  ->
          "object Main { def run(): Unit = { Files.write(\"a\"); val _ = Files.write(\"b\"); println(\"done\") } }"
      ),
      "ignored-result",
      "Files.write(path): its Boolean result is discarded at all 2 calls"
    )
  }

  test("results used by any caller are not ignored") {
    val found = findings(
      "Files.scala" -> "object Files { def write(path: String): Boolean = { println(path); true } }",
      "Main.scala"  -> "object Main { def run(): Boolean = { Files.write(\"a\"); Files.write(\"b\") } }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.IgnoredResult)
  }

  private val Transcoding =
    "Recode.scala" ->
      "import scala.util.Try\nobject Recode { def transcode(in: String, threads: Int = 1, recode: Boolean = true): Try[Int] = Try(in.length + threads); def probe(in: String): Try[Int] = Try(in.length) }"

  test("a Try result every production call unwraps with get is unwrapped") {
    val result = extract(
      Seq(
        Transcoding,
        "Runner.scala" ->
          "object Runner { def flag(): Boolean = true; def count(): Int = 2; def a: Int = Recode.transcode(\"a\").get; def b: Int = Recode.transcode(\"b\", recode = Runner.flag(), threads = Runner.count()).get + Recode.probe(\"c\").get; def c = Recode.probe(\"d\").toOption }"
      ),
      test = Seq("Check.scala" -> "object Check { def one = Recode.transcode(\"c\") }")
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
    assertFinding(
      found,
      "unwrapped-try",
      "Recode.transcode(in, threads, recode): its Try result is unwrapped with get at all 2 production calls"
    )
    assertEquals(found.count(_.rule == Finding.Rule.UnwrappedTry), 1, found.mkString("\n"))
  }

  test("overloads that share parameter names keep their own ignored results") {
    val found = findings(
      "Overloads.scala" -> "object Overloads { def f(x: Int): Int = x + 1; def f(x: String): String = x + \"!\" }",
      "Main.scala"      ->
        "object Main { def run(): String = { Overloads.f(1); Overloads.f(2); Overloads.f(\"a\") } }"
    )
    assertFinding(found, "ignored-result", "Overloads.f(x): its Int result is discarded at all 2 calls")
    assertNoFinding(found)(finding => finding.rule == Finding.Rule.IgnoredResult && finding.detail.contains("String"))
  }

  test("overloads that share parameter names keep their own constant arguments") {
    val found = findings(
      "Overloads.scala" -> "object Overloads { def f(x: Int): Int = x + 1; def f(x: String): String = x + \"!\" }",
      "Main.scala"      ->
        """object Main {
          |  val first  = Overloads.f("a")
          |  val second = Overloads.f("b")
          |  val third  = Overloads.f(1)
          |  val fourth = Overloads.f(1)
          |}""".stripMargin
    )
    assertFinding(found, "constant-argument", "Overloads.f(x).x is always 1 across 2 calls")
    assert(found.count(_.rule == Finding.Rule.ConstantArgument) == 1, found.mkString("\n"))
  }

  test("numeric overloads that share parameter names keep their own constant arguments") {
    val found = findings(
      "Overloads.scala" -> "object Overloads { def f(x: Int): Int = x + 1; def f(x: Long): Long = x + 1L }",
      "Main.scala"      ->
        """object Main {
          |  val first  = Overloads.f(1)
          |  val second = Overloads.f(1)
          |  val third  = Overloads.f(2L)
          |  val fourth = Overloads.f(3L)
          |}""".stripMargin
    )
    assertFinding(found, "constant-argument", "Overloads.f(x).x is always 1 across 2 calls")
    assert(found.count(_.rule == Finding.Rule.ConstantArgument) == 1, found.mkString("\n"))
  }

  test("a boolean method every caller negates is inverted") {
    assertFinding(
      findings(
        "Deadline.scala" -> "object Deadline { def isExpired(): Boolean = true }",
        "Main.scala"     ->
          """object Main {
            |  def first: Boolean = !Deadline.isExpired()
            |  def second: Boolean = !Deadline.isExpired()
            |  def third: Boolean = !Deadline.isExpired()
            |  def fourth: Boolean = !Deadline.isExpired()
            |}""".stripMargin
      ),
      "inverted-boolean",
      "Deadline.isExpired(): its Boolean result is inverted at all 4 calls"
    )
  }

  test("a boolean method negated at fewer than four calls is not inverted") {
    val found = findings(
      "Deadline.scala" -> "object Deadline { def isExpired(): Boolean = true }",
      "Main.scala"     ->
        """object Main {
          |  def first: Boolean = !Deadline.isExpired()
          |  def second: Boolean = !Deadline.isExpired()
          |  def third: Boolean = !Deadline.isExpired()
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.InvertedBoolean)
  }

  test("a boolean method that some caller reads directly is not inverted") {
    val found = findings(
      "Deadline.scala" -> "object Deadline { def isExpired(): Boolean = true }",
      "Main.scala"     ->
        """object Main {
          |  def first: Boolean = !Deadline.isExpired()
          |  def second: Boolean = Deadline.isExpired()
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "inverted-boolean")
  }

  test("a private boolean method negated in every condition of an && or || chain is inverted") {
    assertFinding(
      findings(
        "Visibility.scala" ->
          """object Visibility {
            |  private def hidden(flags: Int): Boolean = (flags & 1) != 0 || (flags & 2) != 0
            |  def first(flags: Int, name: String): Boolean = name.nonEmpty && !hidden(flags)
            |  def second(flags: Int, other: Int): Boolean = !hidden(flags) || other > 3
            |  def third(flags: Int): Boolean = !hidden(flags)
            |  def fourth(flags: Int, other: Int): Boolean = other < 0 && !hidden(flags)
            |}""".stripMargin
      ),
      "inverted-boolean",
      "Visibility.hidden(flags): its Boolean result is inverted at all 4 calls"
    )
  }

  test("a local boolean method negated at every call is inverted") {
    assertFinding(
      findings(
        "Loops.scala" ->
          """object Loops {
            |  def independent(left: String, right: String, terms: List[String]): List[String] = {
            |    def mentions(term: String, name: String): Boolean = term.contains(name)
            |    val wanted = terms.filter(term => !mentions(term, left) && !mentions(term, right))
            |    wanted.filter(term => !mentions(term, "a") && !mentions(term, "b"))
            |  }
            |}""".stripMargin
      ),
      "inverted-boolean",
      "mentions(term, name): its Boolean result is inverted at all 4 calls"
    )
  }

  test("a nullary boolean method negated at every use is inverted") {
    assertFinding(
      findings(
        "Gate.scala" ->
          """class Gate(open: Boolean, forced: Boolean) {
            |  private def ready: Boolean = open && !forced
            |  def first: Boolean = !ready
            |  def second(extra: Boolean): Boolean = extra && !ready
            |  def third(extra: Boolean): Boolean = extra || !ready
            |  def fourth(extra: Boolean): Boolean = !ready || extra
            |}""".stripMargin
      ),
      "inverted-boolean",
      "Gate.ready(): its Boolean result is inverted at all 4 calls"
    )
  }

  test("a boolean method with a using clause negated at every call is inverted") {
    assertFinding(
      findings(
        "Powers.scala" ->
          """object Powers {
            |  private def power(value: Long)(using scale: Int): Boolean = value > 0L && (value & (value - 1L)) == scale
            |  def pairs(a: Long, b: Long)(using Int): Boolean = !power(a) || !power(b)
            |  def single(a: Long)(using Int): Boolean = !power(a)
            |  def quad(a: Long)(using Int): Boolean = !power(a) || a < 0L
            |}""".stripMargin
      ),
      "inverted-boolean",
      "Powers.power(value): its Boolean result is inverted at all 4 calls"
    )
  }

  test("a private boolean method already named as a negation is not inverted") {
    val found = findings(
      "Names.scala" ->
        """object Names {
          |  private def notEmpty(text: String): Boolean = text.nonEmpty
          |  private def isNonZero(value: Int): Boolean = value != 0
          |  private def hasNoParent(depth: Int): Boolean = depth == 0
          |  def first(text: String, value: Int, depth: Int): Boolean =
          |    !notEmpty(text) && !isNonZero(value) && !hasNoParent(depth)
          |  def second(text: String, value: Int, depth: Int): Boolean =
          |    !notEmpty(text) || !isNonZero(value) || !hasNoParent(depth)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "inverted-boolean")
  }

  test("a boolean method that implements a method of a supertype is not inverted") {
    val found = findings(
      "Checks.scala" ->
        """trait Check { def holds(value: Int): Boolean }
          |class Positive extends Check { def holds(value: Int): Boolean = value > 0 }
          |object Use {
          |  def first(check: Positive): Boolean = !check.holds(1)
          |  def second(check: Positive): Boolean = !check.holds(2)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "inverted-boolean")
  }

  test("a boolean method negated at one call and read directly at another is not inverted") {
    val found = findings(
      "Visibility.scala" ->
        """object Visibility {
          |  private def hidden(flags: Int): Boolean = (flags & 1) != 0
          |  def first(flags: Int): Boolean = !hidden(flags)
          |  def second(flags: Int): Boolean = !hidden(flags) && hidden(flags + 1)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "inverted-boolean")
  }

  test("a boolean method negated at a single call is not inverted") {
    val found = findings(
      "Visibility.scala" ->
        """object Visibility {
          |  private def hidden(flags: Int): Boolean = (flags & 1) != 0
          |  def first(flags: Int): Boolean = !hidden(flags)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "inverted-boolean")
  }

  test("a default that the only caller of a private method never relies on is unused") {
    assertFinding(
      findings(
        "Linter.scala" ->
          """object Linter {
            |  private def walk(tree: Int, registry: Int = 0): Int = tree + registry
            |  def run(tree: Int, registry: Int): Int = walk(tree, registry)
            |}""".stripMargin
      ),
      "unused-default",
      "Linter.walk(tree, registry).registry"
    )
  }

  test("only the defaults no call relies on are unused, whether the call names its arguments or not") {
    val found = findings(
      "Render.scala" ->
        """object Render {
          |  def render(text: String, width: Int = 80, indent: Int = 2, fill: Char = ' '): String =
          |    text.take(width) + indent + fill
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val first  = Render.render("a", 10, 4)
          |  val second = Render.render("b", fill = '-', width = 20, indent = 1)
          |  val third  = Render.render("c", 30, 3, '.')
          |}""".stripMargin
    )
    assertFinding(found, "unused-default", "Render.render(text, width, indent, fill).width")
    assertFinding(found, "unused-default", "Render.render(text, width, indent, fill).indent")
    assertNoFinding(found)(finding => finding.rule.id == "unused-default" && finding.detail.contains(".fill"))
  }

  test("a default that some call relies on is used") {
    val found = findings(
      "Render.scala" -> "object Render { def render(text: String, width: Int = 80): String = text.take(width) }",
      "Main.scala"   ->
        """object Main {
          |  val first  = Render.render("a", 10)
          |  val second = Render.render("b")
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "unused-default")
  }

  test("a default that only a named argument leaves out is used") {
    val found = findings(
      "Render.scala" ->
        "object Render { def render(text: String, width: Int = 80, fill: Char = ' '): String = text.take(width) + fill }",
      "Main.scala" ->
        "object Main { val first = Render.render(\"a\", fill = '-'); val second = Render.render(\"b\", 5, '.') }"
    )
    assertFinding(found, "unused-default", "Render.render(text, width, fill).fill")
    assertNoFinding(found)(finding => finding.rule.id == "unused-default" && finding.detail.contains(".width"))
  }

  test("a default that calls pass explicitly is redundant rather than unused") {
    val found = findings(
      "Layout.scala" -> "object Layout { def pad(text: String, size: Int = 16): String = text.take(size) }",
      "Main.scala"   ->
        """object Main {
          |  val first  = Layout.pad("a", 16)
          |  val second = Layout.pad("b", 16)
          |  val third  = Layout.pad("c", 16)
          |  val fourth = Layout.pad("d", 20)
          |  val fifth  = Layout.pad("e", 20)
          |}""".stripMargin
    )
    assertFinding(
      found,
      "redundant-default",
      "Layout.pad(text, size).size is passed its default 16 explicitly at 3 calls"
    )
    assertNoFinding(found)(_.rule.id == "unused-default")
  }

  test("a default that no call relies on and no call passes explicitly is still unused") {
    val found = findings(
      "Layout.scala" -> "object Layout { def pad(text: String, size: Int = 16): String = text.take(size) }",
      "Main.scala"   ->
        """object Main {
          |  val first  = Layout.pad("a", 20)
          |  val second = Layout.pad("b", 30)
          |}""".stripMargin
    )
    assertFinding(found, "unused-default", "Layout.pad(text, size).size")
    assertNoFinding(found)(_.rule.id == "redundant-default")
  }

  test("a default that only a test relies on is used") {
    val result = extract(
      Seq(
        "Render.scala" -> "object Render { def render(text: String, width: Int = 80): String = text.take(width) }",
        "Main.scala"   -> "object Main { val first = Render.render(\"a\", 10) }"
      ),
      Seq("RenderCheck.scala" -> "class RenderCheck { val second = Render.render(\"b\") }")
    )
    assertNoFinding(Smells.findings(result.smells, result.algebra.products, result.graph.nodes))(
      _.rule.id == "unused-default"
    )
  }

  test("a default of a method that a subclass may override or that implements another is not judged") {
    val found = findings(
      "Shapes.scala" ->
        """trait Shape { def area(scale: Int = 1): Int }
          |class Square extends Shape { def area(scale: Int = 1): Int = 4 * scale }
          |class Base { def grow(by: Int = 1): Int = by }
          |object Use {
          |  def run(shape: Shape, square: Square, base: Base): Int = shape.area(2) + square.area(3) + base.grow(4)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "unused-default")
  }

  test("a default of the public API of a library is not judged by the callers of its own build") {
    val result = extract(
      Seq(
        "Api.scala" ->
          """package lib
            |object Client { def fetch(name: String, retries: Int = 3): Int = retries + name.length }
            |object Use { val value = Client.fetch("a", 1) }""".stripMargin
      ),
      libraries = Set("m")
    )
    assertNoFinding(Report.findings(result))(_.rule.id == "unused-default")
  }

  test("a method nothing calls and the defaults of constructors and case classes are not judged") {
    val found = findings(
      "Config.scala" ->
        """class Config(val retries: Int = 3)
          |case class Options(depth: Int = 1)
          |object Config { def spare(count: Int = 1): Int = count }
          |object Use { val config = Config(2); val options = Options(5) }""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "unused-default")
  }

  test("a default that every call of a method or construction relies on is fixed") {
    val found = findings(
      "Tools.scala" ->
        """object Tools {
          |  private def run(name: String, floor: Long = 5): Long = name.length + floor
          |  def first: Long = run("x")
          |}
          |object Twice {
          |  private def run(name: String, floor: Long = 5): Long = name.length + floor
          |  def first: Long  = run("x")
          |  def second: Long = run("yy")
          |}""".stripMargin,
      "Config.scala" ->
        """case class Config(roots: Int, ffmpeg: String = "ffmpeg", jobs: Int = 4)
          |object Use { val one = Config(1, jobs = 8) }""".stripMargin
    )
    assertFinding(found, "fixed-default", "Tools.run(name, floor).floor")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "Twice.run(name, floor).floor")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "Config.ffmpeg")(using Finding.Level.Warning)
    assertNoFinding(found)(finding => finding.rule.id == "fixed-default" && finding.detail.contains("jobs"))
    assertNoFinding(found)(finding => finding.rule.id == "constant-argument" && finding.detail.contains("Twice"))
  }

  test("all-defaulted calls report fixed-default with both remedies, and factory tuning defaults are exempt") {
    val found = findings(
      "Spec.scala" ->
        """object Spec {
          |  def render(
          |      paths: List[String],
          |      title: String = "Acme Billing API",
          |      version: String = "1.0.0"
          |  ): String = s"$title $version: ${paths.mkString(", ")}"
          |}""".stripMargin,
      "Queue.scala" ->
        """class Queue(history: Int, retries: Int) {
          |  def describe: String = s"keeps $history, retries $retries"
          |}
          |object Queue {
          |  def create(history: Int = 50, retries: Int = 3): Queue = new Queue(history, retries)
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  def run: List[String] = List(
          |    Spec.render(List("/accounts")),
          |    Spec.render(List("/invoices")),
          |    Spec.render(List("/payments")),
          |    Queue.create().describe,
          |    Queue.create().describe,
          |    Queue.create().describe
          |  )
          |}""".stripMargin
    )
    assertFinding(found, "fixed-default", "Spec.render(paths, title, version).title")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "require the argument where the method is general")(using
      Finding.Level.Warning
    )
    assertNoFinding(found)(finding => finding.rule.id == "constant-argument" && finding.detail.contains("Spec.render"))
    assertNoFinding(found)(finding => finding.detail.contains("Queue.create"))
  }

  test("a fixed default of a derived shape says that only decoding sets it") {
    val found = findings(
      "Codec.scala" ->
        """trait Codec[A]
          |object Codec { def derived[A](using scala.deriving.Mirror.Of[A]): Codec[A] = new Codec[A] {} }
          |trait Parser[A]
          |object Parser {
          |  inline given derive[A](using m: scala.deriving.Mirror.ProductOf[A]): Parser[A] = new Parser[A] {}
          |}
          |trait Commands[A]
          |object Commands {
          |  inline given derive[A](using m: scala.deriving.Mirror.ProductOf[A], parser: Parser[A]): Commands[A] =
          |    new Commands[A] {}
          |}""".stripMargin,
      "Config.scala" ->
        """enum Config derives Codec {
          |  case Ranking(content: String = "all", top: Int = 50)
          |}
          |case class Options(roots: Int, ffmpeg: String = "ffmpeg")
          |case class Recursed(roots: Int, retries: Int = 3)
          |case class Plain(roots: Int, retries: Int = 3)
          |object Options { def scaled(options: Options, factor: Int = 2): Int = options.roots * factor }
          |object Use {
          |  val scaled = Options.scaled(Options(3)) + Options.scaled(Options(4))
          |  val parser: Parser[Options] = summon[Parser[Options]]
          |  val commands: Commands[Recursed] = summon[Commands[Recursed]]
          |  val one = Config.Ranking(); val two = Config.Ranking()
          |  val a = Options(1); val b = Options(2)
          |  val e = Recursed(1); val f = Recursed(2)
          |  val c = Plain(1); val d = Plain(2)
          |}""".stripMargin
    )
    assertFinding(found, "fixed-default", "Ranking.content", "only decoding")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "Options.ffmpeg", "only decoding")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "Recursed.retries", "only decoding")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "Plain.retries", "require the argument")(using Finding.Level.Warning)
    assertFinding(found, "fixed-default", "factor is never set", "require the argument")(using Finding.Level.Warning)
  }

  private val PaceMain = Seq(
    "Pace.scala" ->
      """object Pace {
        |  val Buckets: Int = 24
        |  def series(samples: List[Double], buckets: Int = Buckets): List[Double] = {
        |    val indexed = samples.toVector
        |    List.tabulate(buckets)(i => indexed.lift(i).getOrElse(0.0))
        |  }
        |}""".stripMargin,
    "Main.scala" ->
      """object Main {
        |  def run: List[List[Double]] = List(Pace.series(List(1.0)), Pace.series(List(2.0)), Pace.series(Nil))
        |}""".stripMargin
  )

  private def paced(test: Seq[(String, String)]): Vector[Finding] = {
    val result = extract(PaceMain, test)
    Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
  }

  test("a defaulted parameter that every call omits and whose default is a constant that tests read is tuning") {
    val found =
      paced(Seq("PaceCheck.scala" -> "object PaceCheck { def ok: Boolean = Pace.series(Nil).size == Pace.Buckets }"))
    assertNoFinding(found)(finding =>
      finding.detail.contains("Pace.series") &&
        (finding.rule == Finding.Rule.ConstantArgument || finding.rule == Finding.Rule.FixedDefault)
    )
  }

  test("a defaulted parameter that every call omits and whose default is a constant no test reads is fixed") {
    val found = paced(Seq("PaceCheck.scala" -> "object PaceCheck { def ok: Boolean = Pace.series(Nil).nonEmpty }"))
    assertFinding(found, "fixed-default", "Pace.series(samples, buckets).buckets")(using Finding.Level.Warning)
  }

  test("a default that a call, a copy, or a derived instance may set is not fixed") {
    val found = findings(
      "Config.scala" ->
        """case class Copied(roots: Int, ffmpeg: String = "ffmpeg")
          |case class Derived(roots: Int, ffmpeg: String = "ffmpeg") derives CanEqual
          |object Use {
          |  val original = Copied(1)
          |  val a        = original.copy(ffmpeg = "other")
          |  val b        = Derived(1)
          |  def run(name: String, floor: Long = 5): Long = if (name.isEmpty) floor else run(name.tail, floor + 1)
          |  val c = run("x")
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "fixed-default")
  }

  test("a default of a later parameter list that a call relies on is not judged") {
    val found = findings(
      "Fold.scala" ->
        """object Fold {
          |  def fold(seed: Int)(step: Int = 1): Int = seed + step
          |  val first  = fold(1)()
          |  val second = fold(2)(3)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule.id == "unused-default")
  }

  test("two flags that take three of their four combinations at literal calls encode three states") {
    val found = findings(
      "Loops.scala" ->
        """object Loops {
          |  private def loop(body: Int, check: Boolean, exhaustible: Boolean): Int =
          |    if (check && exhaustible) body else if (check) body + 1 else if (exhaustible) body + 2 else body + 3
          |  def first: Int  = loop(1, true, false)
          |  def second: Int = loop(2, false, false)
          |  def third: Int  = loop(3, false, true)
          |  def fourth: Int = loop(4, false, false)
          |}""".stripMargin
    )
    assertFinding(
      found,
      "flag-argument",
      "check and exhaustible take only 3 of their 4 combinations across 4 calls"
    )
    assertNoFinding(found)(_.detail.contains("is a literal at all"))
  }

  test("flags are paired among several, each flag in at most one pair") {
    val found = findings(
      "Draw.scala" ->
        """object Draw {
          |  def draw(shape: String, filled: Boolean, dashed: Boolean, bold: Boolean): String =
          |    if (filled && dashed && bold) shape else shape.toLowerCase
          |  val a = draw("a", true, true, true)
          |  val b = draw("b", true, false, true)
          |  val c = draw("c", false, true, true)
          |}""".stripMargin
    )
    assertFinding(found, "flag-argument", "Draw.draw(shape, filled, dashed, bold): filled and dashed take only 3")
    assertNoFinding(found)(finding =>
      finding.detail.contains("dashed is a literal") || finding.detail.contains("filled is a literal")
    )
  }

  test("flags that take all four combinations, or only two, encode no three states") {
    val found = findings(
      "Draw.scala" ->
        """object Draw {
          |  def draw(shape: String, filled: Boolean, dashed: Boolean): String =
          |    if (filled && dashed) shape else shape.toLowerCase
          |  def mirror(shape: String, filled: Boolean, dashed: Boolean): String =
          |    if (filled || dashed) shape else shape.toLowerCase
          |  val a = draw("a", true, true)
          |  val b = draw("b", true, false)
          |  val c = draw("c", false, true)
          |  val d = draw("d", false, false)
          |  val e = mirror("e", true, true)
          |  val f = mirror("f", false, false)
          |  val g = mirror("g", false, false)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.detail.contains("combinations"))
    assertFinding(found, "flag-argument", "Draw.draw(shape, filled, dashed).filled is a literal at all 4 calls")
  }

  test("a flag that some call computes cannot pair with another") {
    val found = findings(
      "Draw.scala" ->
        """object Draw {
          |  def draw(shape: String, filled: Boolean, dashed: Boolean): String =
          |    if (filled && dashed) shape else shape.toLowerCase
          |  def run(flag: Boolean): Unit = {
          |    println(draw("a", true, true))
          |    println(draw("b", true, false))
          |    println(draw("c", false, flag))
          |  }
          |}""".stripMargin
    )
    assertNoFinding(found)(_.detail.contains("combinations"))
  }

  test("two flags a method only stores are data of the value it builds, not states of the caller") {
    val found = findings(
      "Mesh.scala" ->
        """case class Vertex(x: Int, bgra: Boolean, wide: Boolean)
          |object Mesh { def uniform(x: Int, bgra: Boolean, wide: Boolean): Vertex = Vertex(x * 2, bgra, wide) }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val a = Mesh.uniform(1, true, true)
          |  val b = Mesh.uniform(2, false, true)
          |  val c = Mesh.uniform(3, true, false)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.detail.contains("combinations"))
  }

  test("a reference parameter that three calls leave null and others give a value is mostly null") {
    val render =
      method("lib.Api.render", "lib.Api", Vector(field("text", Algebra.Kind.Text), field("style", Algebra.Kind.Other)))
    val found = smells(model(
      methods = Vector(render),
      sites = Map(
        render.name -> Vector(
          site(Algebra.Argument.Word(Algebra.Wording.Text, "a"), Algebra.Argument.Absent),
          site(Algebra.Argument.Word(Algebra.Wording.Text, "b"), Algebra.Argument.Absent),
          site(Algebra.Argument.Word(Algebra.Wording.Text, "c"), Algebra.Argument.Absent),
          site(Algebra.Argument.Word(Algebra.Wording.Text, "d"), Algebra.Argument.Unknown),
          site(Algebra.Argument.Word(Algebra.Wording.Text, "e"), Algebra.Argument.Present)
        )
      )
    ))
    assertFinding(
      found,
      "constant-argument",
      "Api.render.style is null at 3 of 5 calls and given a value at the others"
    )
  }

  test(
    "a reference parameter left null by fewer than three calls, or by every call, or a value-giving one, is not mostly null"
  ) {
    val few    = method("lib.Api.few", "lib.Api", Vector(field("style", Algebra.Kind.Other)))
    val all    = method("lib.Api.all", "lib.Api", Vector(field("style", Algebra.Kind.Other)))
    val none   = method("lib.Api.none", "lib.Api", Vector(field("style", Algebra.Kind.Other)))
    val option = method("lib.Api.option", "lib.Api", Vector(field("style", Algebra.Kind.Optional)))
    val shared = method("lib.Api.shared", "lib.Api", Vector(field("style", Algebra.Kind.Other))).copy(shared = true)
    val over   = method("lib.Api.over", "lib.Api", Vector(field("style", Algebra.Kind.Other))).copy(overriding = true)
    val api    = method("lib.Api.api", "lib.Api", Vector(field("style", Algebra.Kind.Other))).copy(exported = true)
    val mixed  =
      Vector(Algebra.Argument.Absent, Algebra.Argument.Absent, Algebra.Argument.Absent, Algebra.Argument.Unknown)
    val found = smells(model(
      methods = Vector(few, all, none, option, shared, over, api),
      sites = Map(
        few.name    -> Vector(Algebra.Argument.Absent, Algebra.Argument.Absent, Algebra.Argument.Unknown).map(site(_)),
        all.name    -> Vector.fill(4)(site(Algebra.Argument.Absent)),
        none.name   -> Vector.fill(4)(site(Algebra.Argument.Unknown)),
        option.name -> mixed.map(site(_)),
        shared.name -> mixed.map(site(_)),
        over.name   -> mixed.map(site(_)),
        api.name    -> mixed.map(site(_))
      )
    ))
    assertNoFinding(found)(_.detail.contains("is null at"))
  }

  test("a None passed where no Option is expected is an ordinary value, not a null argument") {
    val found = findings(
      "Maybe.scala" -> "object Maybe { def pure[A](a: A): A = a }",
      "Main.scala"  ->
        """object Main {
          |  val a = Maybe.pure(None)
          |  val b = Maybe.pure(None)
          |  val c = Maybe.pure(None)
          |  val d = Maybe.pure(1)
          |}""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.ConstantArgument && finding.detail.contains("Maybe.pure(a).a is null")
    )
  }

  test("a reference parameter that three calls pass null is still mostly null") {
    val found = findings(
      "Label.scala" -> "object Label { def text(value: String): String = value }",
      "Main.scala"  ->
        """object Main {
          |  val a = Label.text(null)
          |  val b = Label.text(null)
          |  val c = Label.text(null)
          |  val d = Label.text("x")
          |}""".stripMargin
    )
    assertFinding(
      found,
      "constant-argument",
      "Label.text(value).value is null at 3 of 4 calls and given a value at the others"
    )
  }

  test("a result kept by one caller and read only by a local method is not ignored") {
    val found = findings(
      "Shapes.scala" ->
        """object Shapes {
          |  def sizes(types: Vector[Int]): Vector[Int] = {
          |    val checked = scala.collection.mutable.Map.empty[Int, Int]
          |    def validate(value: Int, depth: Int): Int = {
          |      require(depth < 8)
          |      if (value > 1) Vector(value / 2).foreach { child =>
          |        val _ = validate(child, depth + 1)
          |      }
          |      checked.getOrElseUpdate(value, value * 4)
          |    }
          |    types.flatMap { value =>
          |      val size = validate(value, 0)
          |      def fits(offset: Int): Boolean = offset <= size
          |      Option.when(fits(value))(value)
          |    }
          |  }
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.IgnoredResult)
  }

  test("a group of three parameters across three methods is not a data clump") {
    assertEquals(clumps(group("trio", "x", "y", "z")("one.A", "two.B", "three.C")), Vector.empty)
  }

  test("primitive numbers of one shape recurring across types are not a data clump") {
    val longs = Vector("a", "b", "c", "d").map(name =>
      Algebra.Field(name, Polynomial.atom("Long"), Algebra.Kind.Number, primitive = true)
    )
    val owners = Vector("one.A", "two.B", "three.C", "four.D", "five.E")
    val found  = clumps(owners.map(owner => method(s"$owner.take", owner, longs)))
    assertEquals(found, Vector.empty, found.mkString("\n"))
  }

  test("parameter groups recurring across types are data clumps") {
    assertFinding(
      findings(
        "Point.scala"  -> "case class Point(x: String, y: String, z: String, w: String)",
        "Render.scala" ->
          """object Render { def plot(x: String, y: String, z: String, w: String, colour: String): String = colour; def erase(x: String, y: String, z: String, w: String): Unit = () }""",
        "Physics.scala" ->
          "object Physics { def push(x: String, y: String, z: String, w: String, force: Double): Double = force }"
      ),
      "data-clump",
      "(w: String, x: String, y: String, z: String) recur in 3 methods across 2 types",
      "already the fields of Point"
    )
  }

  test("inline parameters, which each expansion specialises, are no data clump") {
    val found = findings(
      "Semantics.scala" ->
        """trait Algebra { def add(left: Long, right: Long): Long }
          |object Integer {
          |  inline def sum(inline algebra: Algebra, inline width: Int, inline signed: Boolean, value: Long): Long = algebra.add(value, width)
          |}
          |object Float {
          |  inline def sum(inline algebra: Algebra, inline width: Int, inline signed: Boolean, value: Long): Long = algebra.add(value, 1L)
          |  inline def max(inline algebra: Algebra, inline width: Int, inline signed: Boolean, value: Long): Long = algebra.add(value, 2L)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.DataClump)
  }

  test("an abstraction with one implementation beside it is speculative") {
    val found = findings(
      "Store.scala" -> """trait Store { def get(key: String): Option[String] }
                         |class MemoryStore extends Store { def get(key: String) = None }
                         |trait Codec { def encode(value: Int): String }
                         |class Hex extends Codec { def encode(value: Int) = value.toHexString }
                         |object Main { val decimal: Codec = value => value.toString }""".stripMargin
    )
    assertFinding(found, "single-implementation", "Store has a single implementation, MemoryStore")
    assertNoFinding(found)(_.detail.contains("Codec"))
  }

  test(
    "an abstraction whose one implementation fixes its type parameter to a primitive keeps the implementation fast"
  ) {
    val found = findings(
      "Operands.scala" ->
        """abstract class Operands[A] { def first: A; def both: (A, A) = (first, first) }
          |class Longs(values: Array[Long]) extends Operands[Long] { def first: Long = values(0) }
          |abstract class Labels[A] { def first: A }
          |class Names extends Labels[String] { def first: String = "" }""".stripMargin
    )
    assertFinding(found, "single-implementation", "Labels has a single implementation, Names")
    assertNoFinding(found)(_.detail.contains("Operands"))
  }

  test("two anonymous implementations in one method are not a single implementation") {
    val found = findings(
      "Stores.scala" ->
        """trait Store { def get(key: String): Option[String] }
          |object Stores {
          |  def pair: List[Store] = List(
          |    new Store { def get(key: String) = None },
          |    new Store { def get(key: String) = Some(key) }
          |  )
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.SingleImplementation)
  }

  test("a shared abstraction whose one implementation lies in a platform's sources is not speculative") {
    val found = findings(
      "shared/src/main/scala/Store.scala"    -> "trait Store { def get: Int }",
      "jvm/src/main/scala/MemoryStore.scala" -> "class MemoryStore extends Store { def get = 1 }",
      "shared/src/main/scala/Use.scala"      -> "object Use { def run(store: Store): Int = store.get }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.SingleImplementation)
  }

  test("a single implementation within one platform's sources is still speculative") {
    val found = findings(
      "jvm/src/main/scala/Store.scala"       -> "trait Store { def get: Int }",
      "jvm/src/main/scala/MemoryStore.scala" -> "class MemoryStore extends Store { def get = 1 }"
    )
    assertFinding(found, "single-implementation", "Store has a single implementation, MemoryStore")
  }

  test("an anonymous implementation within one platform's sources is still speculative") {
    val found = findings(
      "jvm/src/main/scala/Store.scala"  -> "trait Store { def get: Int; def put: Int }",
      "jvm/src/main/scala/Stores.scala" ->
        "object Stores { val memory: Store = new Store { def get = 1; def put = 2 } }"
    )
    assertFinding(found, "single-implementation", "Store has a single implementation")
  }

  test("an abstract class declaring implicits for an object to extend is not speculative") {
    val found = findings(
      "Routing.scala" ->
        """abstract class LowerPriority { implicit val fallback: Int = 0 }
          |object Routing extends LowerPriority { def run(implicit n: Int): Int = n }""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.SingleImplementation)
  }

  test("an abstract class with implicits that a class extends is speculative") {
    val found = findings(
      "Routing.scala" ->
        """abstract class LowerPriority { implicit val fallback: Int = 0 }
          |class Routing extends LowerPriority { def run(implicit n: Int): Int = n }""".stripMargin
    )
    assertFinding(found, "single-implementation", "LowerPriority has a single implementation, Routing")
  }

  test("a trait only lambdas implement stands in for a function type, and is not speculative") {
    val found = findings(
      "Kernels.scala" ->
        """trait Kernel { def apply(left: Long, right: Long): Long }
          |object Kernels {
          |  def run(kernel: Kernel): Long = kernel(1L, 2L)
          |  val sum: Long  = run((left, right) => left + right)
          |  val diff: Long = run((left, right) => left - right)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.SingleImplementation)
  }

  test("type parameters always given the same type are fixed") {
    val found = findings(
      "Box.scala" -> """case class Box[A](value: A)
                       |object Lists { def first[A](values: List[A]): Option[A] = values.headOption }
                       |object Main {
                       |  val boxes = List(Box(1), Box(2))
                       |  val heads = List(Lists.first(List("a")), Lists.first(List("b")))
                       |  def wrap[B](value: B): Box[B] = Box(value)
                       |}""".stripMargin
    )
    assertFinding(found, "fixed-type-parameter", "Lists.first: type parameter A is always String across 2 uses")
    assertNoFinding(found)(_.detail.startsWith("Box:"))
  }

  test("calls in a platform twin's own sources do not fix the type parameters of the JVM modules' version of a type") {
    val result = extract(
      Seq(
        "Main.scala"    -> "object Main { def main(args: Array[String]): Unit = println(Wrapper.size) }",
        "Wrapper.scala" -> "object Wrapper { def size = 1 }"
      ),
      twins = Seq(Seq(
        "Wrapper.scala"  -> "object Wrapper { def size = 1; def wrap[A](value: A): List[A] = List(value) }",
        "Explorer.scala" -> "object Explorer { def go = (Wrapper.wrap(1), Wrapper.wrap(2)) }"
      ))
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
    assertNoFinding(found)(_.rule == Finding.Rule.FixedTypeParameter)
  }

  test("fixed type parameters of one definition are named in an order that does not depend on the read") {
    val found = findings(
      "Pairs.scala" ->
        """object Pairs {
          |  def make[B, A](b: B, a: A): (B, A) = (b, a)
          |  val first  = make(1, "a")
          |  val second = make(2, "b")
          |}""".stripMargin
    )
    assertFinding(found, "fixed-type-parameter", "make[A] is String, make[B] is Int")
  }

  test("fixed type parameters of the definitions of one type are one finding that names them") {
    val found = findings(
      "Machines.scala" ->
        """trait Machine {
          |  def bind[A](value: A): A
          |  def leave[A](value: A): A
          |  def keep[A](value: A): A
          |}
          |trait Other { def pick[A](value: A): A }
          |object Run {
          |  def go(machine: Machine, other: Other): Int = {
          |    machine.bind(1) + machine.bind(2) + machine.leave(3) + machine.leave(4) + machine.keep(5) + machine.keep(6) +
          |      other.pick(7) + other.pick(8)
          |  }
          |}""".stripMargin
    ).collect { case finding if finding.rule == Finding.Rule.FixedTypeParameter => finding.detail }
    assertEquals(
      found,
      Vector(
        "3 type parameters of Machine are always given one type each (bind[A] is Int, keep[A] is Int, leave[A] is Int)",
        "Other.pick: type parameter A is always Int across 2 uses"
      )
    )
  }

  test("literal types given as type arguments are told apart, not widened to their class") {
    val found = findings(
      "Floats.scala" ->
        """case class FloatingPoint[W <: Int](bits: Long)
          |object Floats {
          |  def negate[W <: Int](value: FloatingPoint[W]): FloatingPoint[W] = FloatingPoint[W](-value.bits)
          |  val half   = negate(FloatingPoint[16](1L))
          |  val single = negate(FloatingPoint[32](1L))
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FixedTypeParameter)
  }

  test("parameters of recursive methods carry state rather than select behaviour") {
    val found = findings(
      "Scan.scala" -> """object Scan {
                        |  def loop(index: Int, quoted: Boolean): Int =
                        |    if (index > 3) index else if (quoted) loop(index + 1, false) else loop(index + 1, true)
                        |}""".stripMargin,
      "Main.scala" -> "object Main { val first = Scan.loop(0, false); val second = Scan.loop(1, false) }"
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.FlagArgument || finding.rule == Finding.Rule.ConstantArgument
    )
  }

  test("type arguments chosen by given resolution are not fixed by callers") {
    val found = findings(
      "Orders.scala" ->
        """object Orders { given lists[A](using order: Ordering[A]): Ordering[List[A]] = Ordering.by(_.headOption) }
                          |object Main {
                          |  import Orders.given
                          |  val first = summon[Ordering[List[Int]]]
                          |  val second = summon[Ordering[List[Int]]]
                          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FixedTypeParameter)
  }

  test("a use through an export forwarder counts as a use of the method it forwards to") {
    val found = findings(
      "Lowering.scala" ->
        """object Lowering {
          |  def each[W, A](xs: List[A])(f: A => (W, Unit)): (W, Unit) = (f(xs.head)._1, ())
          |}
          |object Front { export Lowering.each }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val a = Front.each[String, Int](List(1))((i: Int) => ("a", ()))
          |  val b = Front.each[String, Int](List(2))((i: Int) => ("b", ()))
          |  val c = Lowering.each[String, String](List("x"))((s: String) => ("c", ()))
          |}""".stripMargin
    )
    assertFinding(found, "fixed-type-parameter", "Lowering.each: type parameter W is always String across 3 uses")
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.FixedTypeParameter && finding.node.name == "Front"
    )
  }

  test("a method used only through an export forwarder is still reported when every use gives one type") {
    val found = findings(
      "Lowering.scala" ->
        """object Lowering {
          |  def each[W, A](xs: List[A])(f: A => (W, Unit)): (W, Unit) = (f(xs.head)._1, ())
          |}
          |object Front { export Lowering.each }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val a = Front.each[String, Int](List(1))((i: Int) => ("a", ()))
          |  val b = Front.each[String, String](List("x"))((s: String) => ("b", ()))
          |}""".stripMargin
    )
    assertFinding(found, "fixed-type-parameter", "Lowering.each: type parameter W is always String across 2 uses")
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.FixedTypeParameter && finding.node.name == "Front"
    )
  }

  test("a generic use through an export forwarder keeps the method's parameter open") {
    val found = findings(
      "Lowering.scala" ->
        """object Lowering { def each[W, A](xs: List[A])(f: A => W): List[W] = xs.map(f) }
          |object Front { export Lowering.each }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  def generic[T](value: T): List[T] = Front.each[T, Int](List(1))((i: Int) => value)
          |  val a = Lowering.each[String, Int](List(1))((i: Int) => "a")
          |  val b = Lowering.each[String, String](List("x"))((s: String) => s)
          |  val c = generic(1)
          |}""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.FixedTypeParameter && finding.detail.contains("each")
    )
  }

  test("an export forwarder of a library's method is not reported") {
    val found = findings(
      "Front.scala" -> "object Front { export scala.collection.immutable.List.fill }",
      "Main.scala"  ->
        """object Main {
          |  val a = Front.fill[String](1)("a")
          |  val b = Front.fill[String](2)("b")
          |  val c = Front.fill[String](3)("c")
          |}""".stripMargin
    )
    assertNoFinding(found)(_.rule == Finding.Rule.FixedTypeParameter)
  }

  test("arguments equal to their parameter's default are redundant") {
    val found = findings(
      "Net.scala" -> """object Net { def connect(host: String, port: Int = 80, secure: Boolean = false): String = host }
                       |case class Config(name: String, retries: Int = 3)""".stripMargin,
      "Main.scala" -> """object Main {
                        |  val first = Net.connect("a", 80)
                        |  val second = Net.connect("b", port = 443)
                        |  val third = Net.connect("c", secure = false)
                        |  val fourth = Net.connect("d", secure = true)
                        |  val config = Config("x", 3)
                        |}""".stripMargin
    )
    assertFinding(
      found,
      "redundant-default",
      "Net.connect(host, port, secure).port is passed its default 80 explicitly at 1 calls"
    )
    assertFinding(found, "redundant-default", "secure is passed its default False explicitly at 1 calls")
    assertFinding(found, "redundant-default", "Config.retries is passed its default 3 explicitly at 1 calls")
    assertNoFinding(found)(_.detail.contains("default 443"))
  }

  test("a member finding is anchored at the member's line, not at its enclosing object") {
    val found = findings(
      "Net.scala" -> """object Net {
                       |  def connect(host: String, port: Int = 80): String = host
                       |}""".stripMargin,
      "Main.scala" -> """object Main {
                        |  val first = Net.connect("a", 80)
                        |  val second = Net.connect("b", 443)
                        |}""".stripMargin
    )
    assertEquals(found.filter(_.rule == Finding.Rule.RedundantDefault).map(_.node.line), Vector(2))
  }

  test("a positional argument followed by a positional argument is not redundant") {
    val found = findings(
      "Net.scala"  -> "object Net { def f(a: Int, b: Option[Int] = None, c: Int = 3): Int = a }",
      "Main.scala" -> """object Main {
                        |  val first = Net.f(1, None, 3)
                        |}""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.RedundantDefault && finding.detail.contains("b is passed its default Absent")
    )
    assertFinding(found, "redundant-default", "c is passed its default 3 explicitly at 1 calls")
  }

  test("a trailing positional argument equal to its default is redundant") {
    val found = findings(
      "Net.scala"  -> "object Net { def f(a: Int, b: Int = 2, c: Option[Int] = None): Int = a }",
      "Main.scala" -> """object Main {
                        |  val first = Net.f(1, 2, None)
                        |}""".stripMargin
    )
    assertFinding(found, "redundant-default", "c is passed its default Absent explicitly at 1 calls")
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.RedundantDefault && finding.detail.contains("b is passed its default 2")
    )
  }

  test("a class and its companion keep their own usages for methods that share a signature") {
    val result = extract(
      Seq(
        "Reg.scala"  -> "class Reg { def get(k: String): String = k }\nobject Reg { def get(k: String): String = k }",
        "Main.scala" ->
          """object Main {
            |  def run(reg: Reg): String = {
            |    Reg.get("a")
            |    Reg.get("b")
            |    reg.get("x") + reg.get("y") + reg.get("z") + reg.get("u") + reg.get("v")
            |  }
            |}""".stripMargin
      )
    )
    assertEquals(
      result.smells.usages.filter(_.method.short.startsWith("Reg.get")).map(usage => usage.calls -> usage.discarded)
        .sorted,
      Vector(2 -> 2, 5 -> 0)
    )
  }

  test("a class and its companion keep their own unused results and fixed defaults") {
    val found = findings(
      "Comparer.scala" ->
        """class Comparer {
          |  def explaining(op: Int, short: Boolean = false): String = op.toString + short
          |}
          |object Comparer {
          |  def explaining(op: Int, short: Boolean = false): String = op.toString + short
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  def run(comparer: Comparer, flag: Boolean): String = {
          |    Comparer.explaining(1)
          |    comparer.explaining(2, true) + comparer.explaining(3, flag)
          |  }
          |}""".stripMargin
    )
    assertEquals(found.count(_.rule == Finding.Rule.UnusedReturnValue), 1, found.mkString("\n"))
    assertEquals(found.count(_.rule == Finding.Rule.FixedDefault), 1, found.mkString("\n"))
  }

  test("methods of anonymous classes in one class keep their own usages") {
    val result = extract(
      Seq(
        "Host.scala" ->
          """class Host {
            |  def one: Runnable = new Runnable {
            |    def get(k: String): String = k
            |    def run(): Unit = { get("a"); get("b") }
            |  }
            |  def two: Runnable = new Runnable {
            |    def get(k: String): String = k
            |    def run(): Unit = println(get("a") + get("b") + get("c"))
            |  }
            |}""".stripMargin
      )
    )
    assertEquals(
      result.smells.usages.filter(_.method.short.endsWith("get(k)")).map(usage => usage.calls -> usage.discarded)
        .sorted,
      Vector(2 -> 2, 3 -> 0)
    )
  }

  test("an argument that shares a short name with its default but is another value is not redundant") {
    val found = findings(
      "Defaults.scala" ->
        """package a { object Defaults { val timeout: Int = sys.props.size } }
          |package b { object Defaults { val timeout: Int = sys.props.size + 1 } }""".stripMargin,
      "Client.scala" ->
        """object Client {
          |  def connect(timeout: Int = a.Defaults.timeout): Int = timeout
          |  def one(): Int = connect(b.Defaults.timeout)
          |  def two(): Int = connect(a.Defaults.timeout)
          |}""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.RedundantDefault && finding.detail.contains("at 2 calls")
    )
    assertFinding(found, "redundant-default", "timeout is passed its default Defaults.timeout explicitly at 1 calls")
  }

  test("named arguments equal to their defaults are redundant, as are positional ones followed only by named") {
    val found = findings(
      "Net.scala"  -> "object Net { def f(a: Int, b: Option[Int] = None, c: Int = 3): Int = a }",
      "Main.scala" -> """object Main {
                        |  val first = Net.f(1, b = None, c = 3)
                        |  val second = Net.f(1, c = 3, b = None)
                        |  val third = Net.f(1, None, c = 3)
                        |  val fourth = Net.f(1, b = Some(2), c = 4)
                        |}""".stripMargin
    )
    assertFinding(found, "redundant-default", "Net.f(a, b, c).b is passed its default Absent explicitly at 3 calls")
    assertFinding(found, "redundant-default", "Net.f(a, b, c).c is passed its default 3 explicitly at 3 calls")
  }

  test("a named argument another call to the same method varies is not redundant, a positional one is") {
    val found = findings(
      "Net.scala"  -> "object Net { def connect(host: String, port: Int = 80): String = host }",
      "Main.scala" -> """object Main {
                        |  def varied(): String =
                        |    Net.connect("a", port = 80) + Net.connect("b", port = 443) +
                        |      Net.connect(port = 80, host = "e")
                        |  def positional(): String = Net.connect("c", 80) + Net.connect("d", port = 443)
                        |}""".stripMargin
    )
    assertFinding(found, "redundant-default", "port is passed its default 80 explicitly at 1 calls")
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.RedundantDefault && finding.detail.contains("at 2 calls")
    )
  }

  test("a parameter every call passes its default to is constant, not redundant") {
    val found = findings(
      "Net.scala"  -> "object Net { def connect(host: String, port: Int = 80): String = host }",
      "Main.scala" -> """object Main {
                        |  val first = Net.connect("a", port = 80)
                        |  val second = Net.connect("b", port = 80)
                        |}""".stripMargin
    )
    assertFinding(found, "constant-argument", "Net.connect(host, port).port is always 80 across 2 calls")
    assertNoFinding(found)(_.rule.id == "redundant-default")
  }

  test("defaults the compiler fills in, as inside a quote, and arguments differing inside Some are not redundant") {
    val found = findings(
      "Codec.scala" -> """import scala.quoted.*
                         |object Codec {
                         |  def group(name: String, minimum: Option[String] = Some("1.0")): String = name
                         |}
                         |object Wire {
                         |  object Codecs {
                         |    @scala.annotation.publicInBinary
                         |    private[Wire] def instance[A](name: String, nullary: Option[A] = None): String = name
                         |  }
                         |  object Macro {
                         |    def impl[A: Type](using Quotes): Expr[String] = '{ Codecs.instance[A]("x") }
                         |    def matched[A: Type](using Quotes): Expr[String] = Type.of[A] match {
                         |      case '[answer] => '{ Codecs.instance[Option[answer]]("y") }
                         |    }
                         |  }
                         |}""".stripMargin,
      "Main.scala" -> """object Main {
                        |  val newer = Codec.group("a", minimum = Some("1.1"))
                        |  val older = Codec.group("b", minimum = Some("1.0"))
                        |}""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.RedundantDefault && finding.detail.contains("nullary")
    )
    assertFinding(found, "redundant-default", "Codec.group(name, minimum).minimum is passed its default Some(\"1.0\")")
  }

  // Model-level cases pin the thresholds and exclusions directly, without compiling sources.
  private def node(key: String, generated: Boolean = false): Node =
    Node(key, "m", Output.Scope.Main, s"$key.scala", line = 1, generated = generated, exported = false, outer = None)

  private def method(name: String, owner: String, fields: Vector[Algebra.Field]): Smells.Method =
    Smells.Method(name, name, name, owner, fields, overriding = false, exported = false, test = false)

  private def field(name: String, kind: Algebra.Kind = Algebra.Kind.Number): Algebra.Field =
    Algebra.Field(name, Polynomial.atom("Int"), kind)

  private def site(arguments: Algebra.Argument*): Algebra.Site =
    Algebra.Site(arguments.toVector, test = false, own = false, location = "Main.scala:1")

  private def smells(model: Smells.Model, nodeOf: String => Node = node(_)): Vector[Finding] = {
    val keys = model.methods.map(_.node) ++ model.usages.map(_.method.node) ++ model.abstractions.map(_.node) ++
      model.instantiations.map(_.node) ++ model.moduleUses.map(_.caller)
    Smells.findings(model, Vector.empty, keys.map(key => key -> nodeOf(key)).toMap)
  }

  private def model(
      methods: Vector[Smells.Method] = Vector.empty,
      sites: Map[String, Vector[Algebra.Site]] = Map.empty,
      usages: Vector[Smells.Usage] = Vector.empty,
      abstractions: Vector[Smells.Abstraction] = Vector.empty,
      instantiations: Vector[Smells.Instantiation] = Vector.empty,
      moduleUses: Vector[Modules.Use] = Vector.empty
  ): Smells.Model = Smells.Model(methods, sites, usages, abstractions, instantiations, Vector.empty, moduleUses)

  test("a text parameter every caller gives the same text is constant") {
    val run   = method("lib.Api.run", "lib.Api", Vector(field("name", Algebra.Kind.Text)))
    val found = smells(model(
      methods = Vector(run),
      sites = Map(run.name -> Vector(
        site(Algebra.Argument.Word(Algebra.Wording.Text, "a")),
        site(Algebra.Argument.Word(Algebra.Wording.Text, "a"))
      ))
    ))
    assertFinding(found, "constant-argument", "Api.run.name is always \"a\" across 2 calls")
  }

  test("a method called once is not constant in what it is passed, and one called twice with one value is") {
    val once  = method("lib.Api.once", "lib.Api", Vector(field("width")))
    val twice = method("lib.Api.twice", "lib.Api", Vector(field("width")))
    val found = smells(model(
      methods = Vector(once, twice),
      sites = Map(
        once.name  -> Vector(site(Algebra.Argument.Number(80))),
        twice.name -> Vector(site(Algebra.Argument.Number(80)), site(Algebra.Argument.Number(80)))
      )
    ))
    assertEquals(found.map(_.detail), Vector("Api.twice.width is always 80 across 2 calls"))
  }

  test("call thresholds are minimums, so more calls than the minimum still count") {
    val run   = method("lib.Api.run", "lib.Api", Vector(field("width")))
    val found = smells(model(
      methods = Vector(run),
      sites = Map(run.name -> Vector.fill(3)(site(Algebra.Argument.Number(80)))),
      usages = Vector(Smells.Usage(run, "Int", calls = 3, discarded = 3, testCalls = 0)),
      instantiations = Vector(Smells.Instantiation("lib.Api.wrap", "lib.Api", "A", Map("Int" -> 3), false, 0))
    ))
    assertFinding(found, "constant-argument", "Api.run.width is always 80 across 3 calls")
    assertFinding(found, "ignored-result", "discarded at all 3 calls")
    assertFinding(found, "fixed-type-parameter", "always Int across 3 uses")
  }

  test("results of methods a supertype, the compiler or another build fixes are not ignored") {
    val plain  = method("lib.Api.plain", "lib.Api", Vector.empty)
    val usages = Vector(
      plain.copy(name = "lib.Api.overriding", overriding = true),
      plain.copy(name = "lib.Api.exported", exported = true)
    ).map(Smells.Usage(_, "Int", calls = 2, discarded = 2, testCalls = 0))
    assertNoFinding(smells(model(usages = usages)))(_.rule == Finding.Rule.IgnoredResult)
  }

  test("results of generated methods are ignored like those of handwritten ones") {
    val usages = Vector(method("lib.Api.generated", "lib.Api", Vector.empty))
      .map(Smells.Usage(_, "Int", calls = 2, discarded = 2, testCalls = 0))
    assertFinding(
      smells(model(usages = usages), node(_, generated = true)),
      "ignored-result",
      "Api.generated: its Int result is discarded at all 2 calls"
    )
  }

  test("a library boolean method every caller inverts is reported, as the name still reads backwards") {
    val ready = method("lib.Api.ready", "lib.Api", Vector.empty).copy(exported = true)
    val found = smells(model(usages =
      Vector(
        Smells.Usage(ready, "Boolean", calls = 4, discarded = 0, testCalls = 0, negated = 4)
      )
    ))

    assertFinding(found, "inverted-boolean", "Api.ready: its Boolean result is inverted at all 4 calls")
  }

  test("a result of a method called once, or of the API of a library, that no caller uses is reported") {
    val single  = method("lib.Api.single", "lib.Api", Vector.empty)
    val library = method("lib.Api.library", "lib.Api", Vector.empty).copy(exported = true)
    val found   = smells(model(usages =
      Vector(
        Smells.Usage(single, "Int", calls = 1, discarded = 1, testCalls = 0),
        Smells.Usage(library, "Int", calls = 2, discarded = 2, testCalls = 0)
      )
    ))

    assertFinding(found, "unused-return-value", "Api.single: its Int result is never used")
    assertFinding(found, "unused-return-value", "Api.library: its Int result is never used")
    assertNoFinding(found)(finding => finding.rule == Finding.Rule.IgnoredResult)
  }

  test("a result that a caller uses is not reported as unused") {
    val single = method("lib.Api.single", "lib.Api", Vector.empty)
    val found  = smells(model(usages = Vector(Smells.Usage(single, "Int", calls = 1, discarded = 0, testCalls = 0))))

    assertNoFinding(found)(finding => finding.rule == Finding.Rule.UnusedReturnValue)
  }

  test(
    "a method with @SuppressWarnings(UnusedReturnValue) is not reported as unused-return-value while an unsuppressed sibling is reported"
  ) {
    val quiet = method("lib.Api.quiet", "lib.Api", Vector.empty).copy(suppressed = LintId.resolve("UnusedReturnValue"))
    val noisy = method("lib.Api.noisy", "lib.Api", Vector.empty)
    val found = smells(model(usages =
      Vector(
        Smells.Usage(quiet, "Int", calls = 1, discarded = 1, testCalls = 0),
        Smells.Usage(noisy, "Int", calls = 1, discarded = 1, testCalls = 0)
      )
    ))

    assertFinding(found, "unused-return-value", "Api.noisy: its Int result is never used")
    assertNoFinding(found)(finding => finding.detail.contains("Api.quiet"))
  }

  test("a reflective lookup of a class of a module the caller does not require is reported") {
    val use   = Modules.Use("lib.App", "lib/App.java", 12, "app.module", "lib.module")
    val found = Smells.findings(
      Smells.Model(Vector.empty, Map.empty, Vector.empty, Vector.empty, Vector.empty, Vector.empty, Vector(use)),
      Vector.empty,
      Map("lib.App" -> node("lib.App"))
    )

    assertFinding(
      found,
      "module-requirement",
      "The module 'app.module' does not have the module 'lib.module' in requirements"
    )
    val finding = found.find(_.rule == Finding.Rule.ModuleRequirement).get
    assertEquals(finding.node.source, "lib/App.java")
    assertEquals(finding.node.line, 12)
  }

  test("an abstraction implemented only in another module is a port, and is not reported") {
    val found = smells(model(abstractions =
      Vector(
        Smells.Abstraction("lib.Store", "lib.Store", "core", Vector(Smells.Implementation("app.Memory", "app"))),
        Smells.Abstraction("lib.Codec", "lib.Codec", "core", Vector(Smells.Implementation("lib.Hex", "core")))
      )
    ))
    assertNoFinding(found)(_.detail.contains("lib.Store"))
    assertFinding(found, "single-implementation", "lib.Codec has a single implementation, lib.Hex")
  }

  test("Scala.js facades are not abstractions") {
    val found = findings(
      "Js.scala"      -> JsStandIns,
      "Facades.scala" ->
        """package lib
          |import scala.scalajs.js
          |@js.native trait Window extends js.Object { def title: String }
          |@js.native class Console extends Window { def title: String = ??? }
          |trait Options extends js.Object { def depth: Int }
          |object Options { def apply(): Options = new Options { def depth = 1 } }
          |trait Store { def get: Int }
          |class Memory extends Store { def get = 1 }""".stripMargin
    )
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.SingleImplementation && !finding.detail.startsWith("lib.Store")
    )
    assertFinding(found, "single-implementation", "lib.Store has a single implementation, lib.Memory")
  }

  test("a Scala.js facade fixes the arguments it takes, so its constant text is no constant argument") {
    val found = findings(
      "Js.scala"      -> JsStandIns,
      "Facades.scala" ->
        """package lib
          |import scala.scalajs.js
          |@js.native trait Hash extends js.Object { def digest(enc: String): String = ??? }
          |@js.native object crypto extends js.Object { def createHash(algo: String): Hash = ??? }
          |object Plain { def createHash(algo: String): String = algo }""".stripMargin,
      "Use.scala" ->
        """package lib
          |object Use {
          |  def run(hash: Hash): String = {
          |    val a = crypto.createHash("sha256").digest("hex")
          |    val b = crypto.createHash("sha256").digest("hex")
          |    val c = Plain.createHash("sha256")
          |    a + b + c + Plain.createHash("sha256")
          |  }
          |}""".stripMargin
    )
    assertFinding(found, "constant-argument", "Plain.createHash(algo).algo is always \"sha256\" across 2 calls")
    assertNoFinding(found)(finding =>
      finding.rule == Finding.Rule.ConstantArgument &&
        (finding.detail.startsWith("crypto.") || finding.detail.startsWith("Hash."))
    )
  }

  test("constant and flag arguments need every value known, and flags count both values") {
    val known   = method("lib.Api.known", "lib.Api", Vector(field("verbose", Algebra.Kind.Flag)))
    val unknown = method("lib.Api.unknown", "lib.Api", Vector(field("verbose", Algebra.Kind.Flag)))
    val found   = smells(model(
      methods = Vector(known, unknown),
      sites = Map(
        known.name   -> Vector(site(Algebra.Argument.True), site(Algebra.Argument.True), site(Algebra.Argument.False)),
        unknown.name -> Vector(site(Algebra.Argument.True), site(Algebra.Argument.Unknown))
      )
    ))
    assertFinding(found, "flag-argument", "Api.known.verbose is a literal at all 3 calls (2 true, 1 false)")
    assertNoFinding(found)(_.detail.contains("unknown"))
  }

  private def group(prefix: String, names: String*)(owners: String*): Vector[Smells.Method] = {
    val fields = names.toVector.map(field(_))
    owners.toVector.map(owner => method(s"$owner.$prefix", owner, fields))
  }

  private def clumps(methods: Vector[Smells.Method]): Vector[Finding] =
    smells(model(methods = methods)).filter(_.rule == Finding.Rule.DataClump)

  test("data clumps need three methods across more than one type") {
    val found = clumps(
      group("same", "a", "b", "c")("one.Same", "one.Same", "one.Same").zipWithIndex.map((method, index) =>
        method.copy(name = s"${method.name}$index", node = s"${method.node}$index")
      ) ++ group("pair", "d", "e", "f")("two.X", "two.Y") ++
        group("many", "g", "h", "i", "j")("four.S", "four.R", "four.Q", "four.P")
    )
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(
      found.head.detail.startsWith("(g: Int, h: Int, i: Int, j: Int) recur in 4 methods across 4 types"),
      found.head.detail
    )
    assertEquals(found.map(_.node.name), Vector("four.P.many"))
  }

  test("two methods sharing six parameters are a data clump only across types") {
    def pair(owners: Vector[String], names: String*) = {
      val shared = names.toVector
      owners.zip(Vector("first", "second")).map((owner, name) =>
        method(s"$owner.$name", owner, (shared :+ name).map(field(_)))
      )
    }
    val across = Vector("one.Commands", "one.Options")
    val found  = clumps(pair(across, "a", "b", "c", "d", "e", "f"))
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(
      found.head.detail.startsWith(
        "(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int) recur in 2 methods across 2 types"
      ),
      found.head.detail
    )
    assertEquals(clumps(pair(across, "a", "b", "c", "d", "e")), Vector.empty)
    assertEquals(clumps(pair(Vector("one.Slider", "one.Slider"), "a", "b", "c", "d", "e", "f")), Vector.empty)
  }

  test("the factories of a Scala.js facade take the options its object takes, and are no data clump") {
    def facade(name: String) =
      s"""@js.native trait $name extends js.Object
         |object $name { def apply(blur: Int, colour: String, left: Int, top: Int): $name = ??? }""".stripMargin
    def plain(name: String) =
      s"""trait $name
         |object $name { def apply(width: Int, label: String, depth: Int, height: Int): $name = ??? }""".stripMargin
    val declarations = Vector("Area", "Bar", "Line").map(facade(_)) ++ Vector("Row", "Column", "Cell").map(plain(_))
    val found        = findings(
      "Js.scala"      -> JsStandIns,
      "Options.scala" -> declarations.mkString("package lib\nimport scala.scalajs.js\n", "\n", "")
    )
    assertFinding(found, "data-clump", "(depth: Int, height: Int, label: String, width: Int) recur in 3 methods")
    assertNoFinding(found)(finding => finding.rule == Finding.Rule.DataClump && finding.detail.contains("blur"))
  }

  test("constructors, and parameters that are the fields of a product, are no shared data clump") {
    val names        = Vector("a", "b", "c", "d", "e", "f")
    val fields       = names.map(field(_))
    val constructors = Vector("Record", "Mutable").map(name => method(s"lib.$name.$name", s"lib.$name", fields))
    assertEquals(clumps(constructors), Vector.empty)
    val converters = Vector(("first", "lib.Codec"), ("second", "lib.Peer")).map((name, owner) =>
      method(s"$owner.$name", owner, fields)
    )
    val product = Algebra.Product(
      "lib.Row",
      "lib.Row",
      "lib.Row",
      fields,
      Set.empty,
      Algebra.Predicate.Known(true),
      Algebra.Access.Open,
      Algebra.Origin.Written
    )
    val nodes = converters.map(_.node).map(key => key -> node(key)).toMap
    val found =
      Smells.findings(model(methods = converters), Vector(product), nodes).filter(_.rule == Finding.Rule.DataClump)
    assertEquals(found, Vector.empty, found.mkString("\n"))
  }

  test("overloads, and a wrapper beside the numbered method it calls, are no shared data clump") {
    val fields    = Vector("a", "b", "c", "d", "e", "f").map(field(_))
    val overloads = Vector("one", "two").map(suffix => method(s"lib.Codec.run($suffix)", "lib.Codec", fields))
    assertEquals(clumps(overloads), Vector.empty)
    val wrapped = Vector(("lib.Image.add", "lib.Image"), ("lib.Peer.add0", "lib.Peer")).map((name, owner) =>
      method(name, owner, fields)
    )
    assertEquals(clumps(wrapped), Vector.empty)
    assertEquals(clumps(overloads :+ method("lib.Other.show", "lib.Other", fields)).size, 1)
  }

  test("a wide data clump is found in signatures too long to enumerate") {
    val shared  = Vector("a", "b", "c", "d", "e", "f", "g", "h")
    val methods = Vector("webp", "vncg", "config").map { name =>
      method(s"cli.$name.run_$name", s"cli.$name", (shared ++ (1 to 5).map(index => s"$name$index")).map(field(_)))
    }
    val found = clumps(methods)
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(
      found.head.detail.startsWith("(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)"),
      found.head.detail
    )
  }

  test("a data clump names the same product whichever order the products arrive in") {
    val fields   = Vector("a", "b", "c", "d").map(field(_))
    val methods  = group("take", "a", "b", "c", "d")("one.Alpha", "two.Beta", "three.Gamma")
    val products = Vector("lib.Metadata", "lib.UploadSession", "lib.Session").map { name =>
      Algebra.Product(
        name,
        name,
        name,
        fields :+ field(name.takeRight(4)),
        Set.empty,
        Algebra.Predicate.Known(true),
        Algebra.Access.Open,
        Algebra.Origin.Written
      )
    }
    val nodes = methods.map(_.node).map(key => key -> node(key)).toMap
    val named = products.permutations.map { order =>
      Smells.findings(model(methods = methods), order, nodes).collect {
        case finding if finding.rule == Finding.Rule.DataClump => finding.detail
      }
    }.toSet
    assertEquals(named.size, 1, named.mkString("\n"))
    assert(named.head.exists(_.endsWith("already the fields of Metadata")), named.head.mkString("\n"))
  }

  test("overlapping data clumps over mostly the same methods are reported once, and disjoint ones each") {
    val shared = Vector("a", "b", "c", "d", "w", "x", "y", "z")
    val found  = clumps(
      group("first", "a", "b", "c", "d")("one.A") ++ group("both", shared*)("one.B") ++
        group("also", shared*)("one.C") ++
        group("last", "w", "x", "y", "z")("one.D") ++ group("other", "p", "q", "r", "s")("two.E", "two.F", "two.G")
    )
    assertEquals(
      found.map(_.detail.takeWhile(_ != ')')).sorted,
      Vector("(a: Int, b: Int, c: Int, d: Int, w: Int, x: Int, y: Int, z: Int", "(p: Int, q: Int, r: Int, s: Int")
    )
  }

  test("primitive parameters in hot classes, and inline methods, are no data clump, since an object would allocate") {
    val primitive = (name: String, shape: String) =>
      Algebra.Field(name, Polynomial.atom(shape), Algebra.Kind.Number, primitive = true)
    val fields =
      Vector(primitive("a", "Int"), primitive("b", "Long"), primitive("c", "Double"), primitive("d", "Short"))
    val methods = Vector("one.A", "one.B", "two.C").map(owner => method(s"$owner.run", owner, fields))
    val keys    = methods.map(_.node)
    def found(hot: Option[Set[String]], reviewed: Vector[Smells.Method]) =
      Smells.findings(
        model(methods = reviewed),
        Vector.empty,
        keys.map(key => key -> node(key)).toMap,
        hot
      ).filter(_.rule == Finding.Rule.DataClump)
    assertEquals(found(None, methods).size, 1)
    assertEquals(found(Some(Set("one.A.run")), methods).size, 0)
    assertEquals(found(None, methods.map(_.copy(inline = true))).size, 0)
  }

  test("primitive parameters recurring in the methods of a hot class are no data clump, references still are") {
    val sources = Seq(
      "Kernels.scala" ->
        """package hot
          |class Operand(val id: Int)
          |object Kernels {
          |  def one(dest: Int, index: Int, size: Int, out: Array[Int]): Unit  = out(dest) = index + size
          |  def two(dest: Int, index: Int, size: Int, out: Array[Int]): Unit  = out(dest) = index - size
          |  def three(dest: Int, index: Int, size: Int, out: Array[Int]): Unit = out(dest) = index * size
          |}
          |object Others {
          |  def four(dest: Int, index: Int, size: Int, out: Array[Int]): Unit = out(dest) = index / size
          |}
          |object Operands {
          |  def one(left: Operand, right: Operand, third: Operand, fourth: Operand): Int  = left.id + right.id + third.id
          |  def two(left: Operand, right: Operand, third: Operand, fourth: Operand): Int  = left.id - right.id - third.id
          |  def three(left: Operand, right: Operand, third: Operand, fourth: Operand): Int = left.id * right.id * third.id
          |}
          |object Calls {
          |  def four(left: Operand, right: Operand, third: Operand, fourth: Operand): Int = left.id
          |}""".stripMargin
    )
    def clumps(hot: Vector[String]) = {
      val result = extract(sources, hot = hot)
      Smells.findings(result.smells, result.algebra.products, result.graph.nodes, result.hot)
        .collect { case finding if finding.rule == Finding.Rule.DataClump => finding.detail }
    }
    assertEquals(clumps(Vector.empty).size, 2, clumps(Vector.empty).mkString("\n"))
    val marked = clumps(Vector("hot.Kernels", "hot.Others", "hot.Operands"))
    assertEquals(marked.size, 1, marked.mkString("\n"))
    assert(marked.head.contains("left: Operand"), marked.head)
  }

  test("every data clump is reported, so a fix shows as one fewer") {
    val methods = (1 to 21).toVector.flatMap(index =>
      group("run", s"a$index", s"b$index", s"c$index", s"d$index")(s"g$index.X", s"g$index.Y", s"g$index.Z")
    )
    assertEquals(clumps(methods).size, 21)
  }

  test("long signatures only contribute their smallest groups to data clumps") {
    val owners                = Vector("p.A", "p.B", "p.C", "p.D", "p.E")
    val shared                = Vector("a", "b", "c", "d")
    def signatures(size: Int) = owners.map(owner =>
      method(s"$owner.run", owner, (shared ++ (5 to size).map(index => s"$owner$index")).map(field(_)))
    )
    def widest(size: Int) = clumps(signatures(size)).map(_.detail.takeWhile(_ != ')').count(_ == ':'))
    assertEquals(widest(10), Vector(4))
    assertEquals(widest(11), Vector(3))
  }

  private def linked(sources: (String, String)*): Vector[Finding] = {
    val result = extract(sources)
    Smells.findings(result.smells, result.algebra.products, result.graph.nodes, edges = result.graph.edges)
  }

  test("an abstraction is not reported when naming its one implementation would close a file cycle") {
    val found = linked(
      "Context.scala"  -> "package lib\ntrait Context { def emit(op: Int): Unit }",
      "Family.scala"   -> "package lib\nobject Family { def lower(context: Context): Unit = context.emit(1) }",
      "Compiler.scala" ->
        """package lib
          |class Compiler extends Context {
          |  def emit(op: Int): Unit = ()
          |  def run(): Unit = Family.lower(this)
          |}""".stripMargin
    )
    assertNoFinding(found)(_.detail.contains("Context"))
  }

  test("an abstraction whose one implementation is apart from its users is still reported") {
    val found = linked(
      "Store.scala"    -> "package lib\ntrait Store { def put(key: Int): Unit }",
      "MapStore.scala" -> "package lib\nclass MapStore extends Store { def put(key: Int): Unit = () }",
      "User.scala"     -> "package lib\nobject User { def save(store: Store): Unit = store.put(1) }"
    )
    assertFinding(found, "single-implementation", "lib.Store has a single implementation, lib.MapStore")
  }

  test("a concrete mixin trait is not an abstraction, while one declaring an abstract member is") {
    val mixin = linked(
      "Machine.scala" -> "package lib\ntrait Machine { def park(): Int; def jump(): Int }",
      "Pending.scala" -> "package lib\ntrait Pending extends Machine { def park(): Int = -1 }",
      "Run.scala"     -> "package lib\nclass Run extends Machine with Pending { def jump(): Int = 0 }"
    )
    assertNoFinding(mixin)(_.detail.contains("Pending"))
    val declaring = linked(
      "Machine.scala" -> "package lib\ntrait Machine { def park(): Int; def jump(): Int }",
      "Pending.scala" -> "package lib\ntrait Pending extends Machine { def park(): Int = -1; def extra(): Int }",
      "Run.scala"     -> "package lib\nclass Run extends Pending { def jump(): Int = 0; def extra(): Int = 1 }"
    )
    assertFinding(declaring, "single-implementation", "lib.Pending has a single implementation, lib.Run")
  }

  test("a concrete mixin trait named as a type is an abstraction") {
    val found = linked(
      "Machine.scala" -> "package lib\ntrait Machine { def park(): Int; def jump(): Int }",
      "Pending.scala" -> "package lib\ntrait Pending extends Machine { def park(): Int = -1 }",
      "Run.scala"     -> "package lib\nclass Run extends Machine with Pending { def jump(): Int = 0 }",
      "Use.scala"     -> "package lib\nobject Use { def run(pending: Pending): Int = pending.park() }"
    )
    assertFinding(found, "single-implementation", "lib.Pending has a single implementation, lib.Run")
  }

  private def clumpsIn(sources: (String, String)*): Vector[String] = {
    val result = extract(sources)
    Smells.findings(result.smells, result.algebra.products, result.graph.nodes, result.hot)
      .view.collect { case finding if finding.rule == Finding.Rule.DataClump => finding.detail }.toVector
  }

  test("defs local to an inline method are no data clump, since each expansion specialises them") {
    val context =
      """class Ctx {
        |  def each(body: Int => Unit): Unit = ()
        |  def read(lane: Int, source: Int): Long = lane.toLong + source
        |  def set(lane: Int, target: Int, value: Long): Unit = ()
        |}""".stripMargin
    val loops = Seq(
      "Loops.scala" ->
        s"""package loops
           |$context
           |class Loop(val context: Ctx) {
           |  inline def unary(dst: Int, src: Int): Unit = {
           |    def lanes(context: Ctx, dst: Int, src: Int): Unit = context.each(l => context.set(l, dst, context.read(l, src)))
           |    lanes(context, dst, src)
           |  }
           |  inline def broadcast(dst: Int, src: Int): Unit = {
           |    def lanes(context: Ctx, dst: Int, src: Int): Unit = context.each(l => context.set(l, dst, context.read(0, src)))
           |    lanes(context, dst, src)
           |  }
           |  inline def reduce(dst: Int, src: Int): Unit = {
           |    def lanes(context: Ctx, dst: Int, src: Int): Unit = context.each(l => context.set(dst, l, context.read(l, src)))
           |    lanes(context, dst, src)
           |  }
           |}""".stripMargin
    )
    assertEquals(clumpsIn(loops*), Vector.empty)
    val methods = Seq(
      "Methods.scala" ->
        s"""package loops
           |$context
           |object A {
           |  def unary(context: Ctx, dst: Int, src: Int, width: Int): Unit = context.each(l => context.set(l, dst, context.read(l, src)))
           |  def move(context: Ctx, dst: Int, src: Int, width: Int): Unit = context.each(l => context.set(l, src, context.read(l, dst)))
           |}
           |object B {
           |  def broadcast(context: Ctx, dst: Int, src: Int, width: Int): Unit = context.each(l => context.set(l, dst, context.read(0, src)))
           |}""".stripMargin
    )
    assertEquals(clumpsIn(methods*).size, 1, clumpsIn(methods*).mkString("\n"))
  }

  test("any-typed parameters recurring across methods are no data clump, typed ones still are") {
    val untyped = Seq(
      "Fragments.scala" ->
        """package render
          |trait Fragments { def storeElement(pointer: Any, offset: Any, bytes: Any, value: Any, length: Any): Unit = () }
          |trait Images { def storeLevel(offset: Any, bytes: Any, value: Any, length: Any): Unit = () }
          |trait Tensors { def storeAbsolute(address: Any, offset: Any, bytes: Any, value: Any, pointee: Any, length: Any): Unit = () }""".stripMargin
    )
    assertEquals(clumpsIn(untyped*), Vector.empty)
    val typed = Seq(
      "Fragments.scala" ->
        """package render
          |trait Fragments { def storeElement(pointer: Long, offset: Int, bytes: Array[Byte], value: Long, length: Int): Unit = () }
          |trait Images { def storeLevel(offset: Int, bytes: Array[Byte], value: Long, length: Int): Unit = () }
          |trait Tensors { def storeAbsolute(address: Long, offset: Int, bytes: Array[Byte], value: Long, length: Int): Unit = () }""".stripMargin
    )
    assertEquals(clumpsIn(typed*).size, 1, clumpsIn(typed*).mkString("\n"))
  }

  test("methods every call of which passes literals for their parameters are row templates, not data clumps") {
    def sources(arguments: (String, String, String, String) => String) = Seq(
      "Forms.scala" ->
        """package forms
          |object Chains {
          |  def chain(opcode: String, first: String, second: String, third: String): Vector[String] =
          |    Vector(opcode, first, second, third)
          |}
          |object Loads {
          |  def load(opcode: String, first: String, second: String, third: String): Vector[String] =
          |    Vector(opcode, "pointer", first, second, third)
          |  def store(opcode: String, first: String, second: String, third: String): Vector[String] =
          |    Vector(opcode, "pointer", second, first, third)
          |}
          |object Rows {
          |  def table(opcode: String, first: String, second: String, third: String): Vector[Vector[String]] = Vector(
          |    Chains.chain(%s),
          |    Loads.load(%s),
          |    Loads.store(%s)
          |  )
          |}""".stripMargin.format(
          arguments("OpAccessChain", "member", "index", "lane"),
          arguments("OpLoadKHR", "layout", "stride", "offset"),
          arguments("OpStoreKHR", "layout", "stride", "offset")
        )
    )
    assertEquals(clumpsIn(sources((_, _, _, _) => "\"op\", \"x\", \"y\", \"z\"")*), Vector.empty)
    val computed = (_: String, _: String, _: String, _: String) => "opcode, first, second, third"
    val fired    = clumpsIn(sources(computed)*)
    assertEquals(fired.size, 1, fired.mkString("\n"))
  }

  test("every parameter list of a method takes part in data clumps, not only the first") {
    val sources = Seq(
      "Contexts.scala" ->
        """package contexts
          |class Site
          |object A { def one(x: Int)(site: Site, y: Long, k: Int, m: Int): Int = x + k + m }
          |object B { def two(z: Int)(site: Site, y: Long, k: Int, m: Int): Int = z - k * m }
          |object C { def three(w: Int)(site: Site, y: Long, k: Int, m: Int): Int = w * k - m }""".stripMargin
    )
    val found = clumpsIn(sources*)
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(found.head.startsWith("(k: Int, m: Int, site: Site, y: Long)"), found.head)
  }

  test("context parameters are no data clump, so passing a recurring value as one is no clump of its own") {
    val lowering = Seq(
      "Lowering.scala" ->
        """package lower
          |class Operand
          |class Site
          |object A { def lower(resultType: Operand, dest: Operand)(using site: Site): Int = 1 }
          |object B { def emit(resultType: Operand, dest: Operand)(using site: Site): Int = 2 }
          |object C { def fold(resultType: Operand, dest: Operand)(using site: Site): Int = 3 }""".stripMargin
    )
    assertEquals(clumpsIn(lowering*), Vector.empty)
    val widened = Seq(
      "Lowering.scala" ->
        """package lower
          |class Operand
          |class Site
          |object A { def lower(resultType: Operand, dest: Operand, height: Int, width: Int)(using site: Site): Int = 1 }
          |object B { def emit(resultType: Operand, dest: Operand, height: Int, width: Int)(using site: Site): Int = 2 }
          |object C { def fold(resultType: Operand, dest: Operand, height: Int, width: Int)(using site: Site): Int = 3 }""".stripMargin
    )
    val found = clumpsIn(widened*)
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(found.head.startsWith("(dest: "), found.head)
    assert(found.head.contains("width: Int"), found.head)
    assert(!found.head.contains("site"), found.head)
  }

  test("a recurring triple in an explicit later parameter list is a data clump") {
    val found = clumpsIn(
      "Later.scala" ->
        """package later
          |class Site
          |object A { def one(a: Int)(y: Long, z: Int, w: Int, x: Int): Int = a }
          |object B { def two(b: Int)(y: Long, z: Int, w: Int, x: Int): Int = b + 1 }
          |object C { def three(c: Int)(y: Long, z: Int, w: Int, x: Int)(using site: Site): Int = c + 2 }""".stripMargin
    )
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(found.head.startsWith("(w: Int, x: Int, y: Long, z: Int)"), found.head)
  }

  private val Mainargs = Seq(
    "Mainargs.scala" ->
      """package mainargs
        |class main(doc: String = "") extends scala.annotation.StaticAnnotation
        |class arg(doc: String = "", positional: Boolean = false) extends scala.annotation.StaticAnnotation""".stripMargin
  )

  test("annotated parameters that several entry points declare alike are a data clump a case class names once") {
    val result = extract(
      Seq(
        "Commands.scala" ->
          """import mainargs.arg
            |import mainargs.main
            |object Commands {
            |  val ApplyDoc = "perform the work"
            |  val LogDoc   = "run log"
            |  @main def webp(@arg(doc = ApplyDoc) apply: Boolean, @arg(doc = LogDoc) log: Option[String] = None, @arg(doc = "quality") quality: Int = 90): Unit = ()
            |  @main def vncg(@arg(doc = ApplyDoc) apply: Boolean, @arg(doc = LogDoc) log: Option[String] = None, @arg(doc = "output") out: String = ""): Unit = ()
            |  @main def tidy(@arg(doc = ApplyDoc) apply: Boolean, @arg(doc = LogDoc) log: Option[String] = None): Unit = ()
            |  @main def other(@arg(doc = "something else") apply: Boolean, @arg(doc = LogDoc) log: Option[String] = None): Unit = ()
            |  def helper(apply: Boolean, log: Option[String]): Unit = ()
            |  def again(apply: Boolean, log: Option[String]): Unit = ()
            |  def third(apply: Boolean, log: Option[String]): Unit = ()
            |}""".stripMargin
      ),
      dependencies = Mainargs
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
      .filter(_.rule == Finding.Rule.DataClump)
    assertFinding(
      found,
      "data-clump",
      "@arg(doc = ApplyDoc) apply",
      "@arg(doc = LogDoc) log",
      "recur in 3 @main methods",
      "Commands.webp",
      "@main case class"
    )(using Finding.Level.Info)
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("a method-level suppression silences constant-argument on that method without silencing siblings") {
    val result = extract(
      Seq(
        "Pager.scala" ->
          """object Pager {
            |  @SuppressWarnings(Array("bonsai:constant-argument"))
            |  def quiet(items: List[String], size: Int): List[String] = items.take(size)
            |  def loud(items: List[String], size: Int): List[String]  = items.take(size)
            |  def main(args: Array[String]): Unit = {
            |    val xs = args.toList
            |    println(quiet(xs, 20))
            |    println(quiet(xs.reverse, 20))
            |    println(quiet(xs.sorted, 20))
            |    println(loud(xs, 20))
            |    println(loud(xs.reverse, 20))
            |    println(loud(xs.sorted, 20))
            |  }
            |}""".stripMargin
      )
    )
    val raw = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
      .filter(_.rule == Finding.Rule.ConstantArgument)
    val found = Report(raw, result.graph.nodes, Report.Options(Set.empty, Set.empty, Set.empty, info = true))
    assertEquals(found.size, 1, found.mkString("\n"))
    assert(found.head.finding.detail.contains("Pager.loud"), found.head.finding.detail)
  }

  test("string-enum reports a closed set of string literals compared with literals on a field or parameter") {
    val result = extract(
      Seq(
        "Login.scala" ->
          """package app
            |case class Reply(status: String, instructions: String)
            |case class Free(tag: String)
            |case class Unchecked(code: String)
            |case class Single(kind: String)
            |case class EmptyChecked(label: String)
            |object Login {
            |  def start(binary: Option[String], key: Boolean): Reply =
            |    binary match {
            |      case None           => Reply("FAILED", "not found")
            |      case Some(_) if key => Reply("REQUIRES_INPUT", "paste a key")
            |      case Some(foundAt)  => Reply("PENDING", s"opened by $foundAt")
            |    }
            |  def render(level: String): String = level match {
            |    case "INFO" => "ok"
            |    case "WARN" => "careful"
            |    case _      => "stop"
            |  }
            |  def main(args: Array[String]): Unit = {
            |    val reply = start(args.headOption, args.sizeIs > 1)
            |    println(if (reply.status == "PENDING") "waiting" else reply.instructions)
            |    println(render("INFO") + render("WARN") + render("ERROR"))
            |    val f1 = Free("A")
            |    val f2 = Free(args.headOption.getOrElse("B"))
            |    println(f1.tag == "A" || f2.tag == "B")
            |    val u1 = Unchecked("X")
            |    val u2 = Unchecked("Y")
            |    println(u1.code + u2.code)
            |    val s1 = Single("ONLY")
            |    val s2 = Single("ONLY")
            |    println(s1.kind == "ONLY" && s2.kind == "ONLY")
            |    val e1 = EmptyChecked("A")
            |    val e2 = EmptyChecked("B")
            |    println(e1.label == "" || e2.label == "")
            |  }
            |}""".stripMargin
      )
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
      .filter(_.rule == Finding.Rule.StringEnum)
    assertEquals(found.size, 2, found.mkString("\n"))
    assertFinding(found, "string-enum", "Reply.status", "\"FAILED\"", "\"PENDING\"", "\"REQUIRES_INPUT\"", "enum")
    assertFinding(found, "string-enum", "Login.render(level).level", "\"ERROR\"", "\"INFO\"", "\"WARN\"", "enum")
  }

  test("string-enum detects case-class pattern matches and set membership, and ignores test-only comparisons") {
    val result = extract(
      Seq(
        "States.scala" ->
          """package app
            |case class Job(state: String)
            |case class Task(phase: String)
            |case class OnlyTested(name: String)
            |object Runner {
            |  def label(job: Job): String = job match {
            |    case Job("DONE") => "finished"
            |    case _           => "running"
            |  }
            |  def active(task: Task): Boolean = Set("OPEN", "WAIT").contains(task.phase)
            |  def main(args: Array[String]): Unit = {
            |    println(label(Job("DONE")) + label(Job("BUSY")))
            |    println(active(Task("OPEN")) || active(Task("WAIT")))
            |    val a = OnlyTested("ALPHA")
            |    val b = OnlyTested("BETA")
            |    println(a.name + b.name)
            |  }
            |}""".stripMargin
      ),
      test = Seq(
        "StatesSuite.scala" ->
          """package app
            |object StatesSuite {
            |  def check(x: OnlyTested): Boolean = x.name == "ALPHA"
            |}""".stripMargin
      )
    )
    val found = Smells.findings(result.smells, result.algebra.products, result.graph.nodes)
      .filter(_.rule == Finding.Rule.StringEnum)
    assertEquals(found.size, 2, found.mkString("\n"))
    assertFinding(found, "string-enum", "Job.state", "\"BUSY\"", "\"DONE\"", "enum")
    assertFinding(found, "string-enum", "Task.phase", "\"OPEN\"", "\"WAIT\"", "enum")
  }

  test("a call an inline method makes through an accessor is a call of the method the accessor reaches") {
    val found = findings(
      "A.scala" ->
        """package other
          |object A extends demo.Suite {
          |  def go(store: demo.Store): Unit = { demo.Entry.add(store, "nvidia"); each("nvidia") }
          |}""".stripMargin,
      "Z.scala" ->
        """package demo
          |class Store { private[demo] def put(label: String, size: Int): Unit = println(label * size) }
          |object Entry {
          |  inline def add(store: Store, label: String): Unit = store.put(label, 1)
          |  def both(store: Store): Unit = { store.put("host", 1); store.put("host", 2) }
          |}
          |trait Suite {
          |  protected def open(label: String, size: Int): Unit = println(label * size)
          |  inline def each(label: String): Unit = open(label, 1)
          |  def both(): Unit = { open("host", 1); open("host", 2) }
          |}""".stripMargin
    )
    assertEquals(found.filter(_.rule == Finding.Rule.ConstantArgument).map(_.detail), Vector.empty)
  }

  private val EffectStubs = Seq(
    "IO.scala" ->
      """package cats.effect {
        |  trait IO[+A] {
        |    def map[B](f: A => B): IO[B]
        |    def flatMap[B](f: A => IO[B]): IO[B]
        |    def void: IO[Unit]
        |    def as[B](b: B): IO[B]
        |    def productR[B](that: IO[B]): IO[B]
        |  }
        |}
        |package syntax {
        |  import cats.effect.IO
        |  trait ApplyOps[A] { def >>[B](that: IO[B]): IO[B]; def *>[B](that: IO[B]): IO[B] }
        |  trait TraverseOps[A] { def traverse_[B](f: A => IO[B]): IO[Unit] }
        |  object all {
        |    implicit def toApplyOps[A](fa: IO[A]): ApplyOps[A]                       = ???
        |    implicit def toTraverseOps[A](all: scala.List[A]): TraverseOps[A] = ???
        |  }
        |  trait Deferred { def complete(value: Int): IO[Boolean] }
        |}""".stripMargin
  )

  test("a Boolean or an Option that an effect of the build gives is reported where an effect operation drops it") {
    val result = extract(
      Seq(
        "Jobs.scala" ->
          """import cats.effect.IO
            |import syntax.all.*
            |object Store {
            |  def claim(id: Int): IO[Boolean]        = ???
            |  def owner: IO[Option[String]]          = ???
            |  def next: IO[Unit]                     = ???
            |}
            |object Jobs {
            |  def chained: IO[Unit]                  = Store.claim(1) >> Store.next
            |  def starred: IO[Unit]                  = Store.owner *> Store.next
            |  def product: IO[Unit]                  = Store.claim(2).productR(Store.next)
            |  def voided: IO[Unit]                   = Store.claim(3).void
            |  def replaced: IO[String]               = Store.claim(4).as("done")
            |  def traversed(ids: List[Int]): IO[Unit] = ids.traverse_(id => Store.claim(id))
            |  def mapped: IO[Int]                    = Store.claim(5).map(_ => scala.util.Random.nextInt())
            |}""".stripMargin
      ),
      dependencies = EffectStubs
    )
    val found = Report.findings(result).filter(_.rule.id == "ignored-effect-result")
    assertEquals(
      found.map(finding => finding.node.line -> finding.detail).sorted,
      Vector(
        9  -> "Store.claim: >> over IO drops its Boolean result; use the result, or have the method return IO[Unit]",
        10 ->
          "Store.owner: *> over IO drops its Option[String] result; use the result, or have the method return IO[Unit]",
        11 ->
          "Store.claim: productR over IO drops its Boolean result; use the result, or have the method return IO[Unit]",
        12 -> "Store.claim: void over IO drops its Boolean result; use the result, or have the method return IO[Unit]",
        13 -> "Store.claim: as over IO drops its Boolean result; use the result, or have the method return IO[Unit]",
        14 ->
          "Store.claim: traverse_ over IO drops its Boolean result; use the result, or have the method return IO[Unit]",
        15 -> "Store.claim: map over IO drops its Boolean result; use the result, or have the method return IO[Unit]"
      )
    )
    assert(found.forall(_.level == Finding.Level.Warning), found.mkString("\n"))
    assert(!Finding.Rule.IgnoredEffectResult.fatal)
  }

  test("a dropped effect of a library, of another payload, or one the compiler plugin reports is not reported") {
    val result = extract(
      Seq(
        "Jobs.scala" ->
          """import cats.effect.IO
            |import syntax.all.*
            |final class Broken extends RuntimeException
            |object Store {
            |  val pending: IO[Boolean]                 = ???
            |  def claim: IO[Boolean]                   = ???
            |  def load: IO[Either[String, Int]]        = ???
            |  def failed: IO[Option[Broken]]           = ???
            |  def count: IO[Int]                       = ???
            |  def next: IO[Unit]                       = ???
            |}
            |object Jobs {
            |  def library(done: syntax.Deferred): IO[Unit] = done.complete(1) >> Store.next
            |  def held(flag: IO[Boolean]): IO[Unit]        = flag >> Store.pending >> Store.next
            |  def suggested: IO[String]                    = Store.claim.map(_ => "ok")
            |  def either: IO[Unit]                         = Store.load >> Store.next
            |  def failure: IO[Unit]                        = Store.failed >> Store.next
            |  def plain: IO[Unit]                          = Store.count >> Store.next >> Store.next
            |  def used: IO[Unit]                           = Store.claim.flatMap(_ => Store.next)
            |  @SuppressWarnings(Array("bonsai:ignored-effect-result"))
            |  def warmUp: IO[Unit]                         = Store.claim >> Store.next
            |  def reported: IO[Unit]                       = Store.claim >> Store.next
            |}""".stripMargin
      ),
      dependencies = EffectStubs
    )
    val found = Report.findings(result).filter(finding =>
      finding.rule.id == "ignored-effect-result" && !finding.suppressedBy(finding.suppressed)
    )
    assertEquals(found.map(_.node.line), Vector(22), found.mkString("\n"))
  }

  test("a dropped result of an effect method whose signature a library gives is not reported") {
    val result = extract(
      Seq(
        "Jobs.scala" ->
          """import cats.effect.IO
            |import syntax.all.*
            |trait Gate { def open: IO[Boolean] }
            |final class Signal extends syntax.Deferred, Gate {
            |  override def complete(value: Int): IO[Boolean] = ???
            |  def open: IO[Boolean]                          = ???
            |}
            |object Jobs {
            |  def next: IO[Unit]                    = ???
            |  def inherited(signal: Signal): IO[Unit] = signal.complete(1) >> next
            |  def declared(signal: Signal): IO[Unit]  = signal.open >> next
            |}""".stripMargin
      ),
      dependencies = EffectStubs
    )
    val found = Report.findings(result).filter(_.rule.id == "ignored-effect-result")
    assertEquals(found.map(_.node.line), Vector(11), found.mkString("\n"))
  }
}
