package net.kurobako.bonsai.analysis

class InvariantsSuite extends AnalysisSuite {
  private def findings(sources: (String, String)*): Vector[Finding] = findingsWithTests(sources, Nil)

  private def findingsWithTests(main: Seq[(String, String)], test: Seq[(String, String)]): Vector[Finding] = {
    val result = extract(main, test)
    Invariants.findings(result.algebra, result.graph.nodes)
  }

  private def findingsWithDependencies(
      main: Seq[(String, String)],
      dependencies: Seq[(String, String)]
  ): Vector[Finding] = {
    val result = extract(main, dependencies = dependencies)
    Invariants.findings(result.algebra, result.graph.nodes)
  }

  test("an invariant that excludes states of optional fields describes a sum") {
    assertFinding(
      findings(
        "Source.scala" ->
          "case class Source(toolkit: Option[String], image: Option[Int]) { require(toolkit.isEmpty || image.isEmpty) }"
      ),
      "invariant-sum",
      "rejects 1 of 4 states of (toolkit, image)",
      "1 + Int + String valid",
      "as a sum: none | image | toolkit"
    )
  }

  test("a flag equal to an option's presence is redundant") {
    assertFinding(
      findings("Load.scala" ->
        "case class Load(done: Boolean, value: Option[Int]) { require(done == value.isDefined) }"),
      "invariant-redundant",
      "done is determined by (value)"
    )
  }

  test("an invariant that forces a value makes the field constant") {
    assertFinding(
      findings("Ready.scala" -> "case class Ready(value: Option[Int]) { require(value.isDefined) }"),
      "invariant-constant",
      "forces value to Present"
    )
  }

  test("a forced value is named as the code writes it") {
    assertFinding(
      findings(
        "Access.scala" ->
          """enum Mode { case Load, Store }
            |case class Access(mode: Mode) { require(mode == Mode.Load) }""".stripMargin
      ),
      "invariant-constant",
      "forces mode to Load;"
    )
  }

  test("enum tags take part in the decomposition") {
    assertFinding(
      findings(
        "Access.scala" ->
          """enum Mode { case Load, Store }
                            |case class Access(mode: Mode, value: Option[Int]) { require(mode != Mode.Load || value.isEmpty) }""".stripMargin
      ),
      "invariant-sum",
      "rejects 1 of 4 states",
      "as a sum: mode=Load | mode=Store | mode=Store+value"
    )
  }

  test("constructions with literal arguments that break the invariant are violations") {
    assertFinding(
      findings(
        "Size.scala" -> "case class Size(count: Int) { require(count >= 0 && 64 >= count) }",
        "Main.scala" -> "object Main {\n  val ok = Size(2)\n  val negative = Size(-1)\n  val large = Size(65)\n}"
      ),
      "invariant-violation",
      "2 constructions violate the invariant",
      "Main.scala:3",
      "Main.scala:4"
    )
  }

  test("collections kept the same size are parallel") {
    assertFinding(
      findings(
        "Table.scala" ->
          "case class Table(names: Vector[String], values: Vector[Int]) { require(names.size == values.length) }"
      ),
      "parallel-collections",
      "names and values are kept the same size"
    )
  }

  test("collections required to differ in size, or the same size only as an alternative, are not parallel") {
    val found = findings(
      "Ragged.scala" ->
        "case class Ragged(names: Vector[String], values: Vector[Int]) { require(names.size != values.size) }",
      "Loose.scala" ->
        "case class Loose(names: Vector[String], values: Vector[Int]) { require(names.isEmpty || names.size == values.size) }",
      "Strict.scala" ->
        "case class Strict(names: Vector[String], values: Vector[Int]) { require(names.nonEmpty && names.size == values.size) }"
    )
    assertEquals(found.filter(_.rule.id == "parallel-collections").map(_.node.name), Vector("Strict"))
  }

  test("a factory beside a constructor that validates skips no check, so constructing directly bypasses nothing") {
    def port(name: String, body: String) =
      s"$name.scala" ->
        s"case class $name(number: Int) $body\nobject $name { def of(number: Int): Option[$name] = Some(new $name(number)) }"
    val found = findings(
      port("Required", "{ require(number > 0) }"),
      port("Asserted", "{ assert(number > 0) }"),
      port("Thrown", "{ val half: Int = if (number > 0) number / 2 else throw new IllegalArgumentException }"),
      port("Later", "{ def check(): Unit = require(number > 0) }"),
      "Main.scala" -> "object Main { def all = (Required(1), Asserted(1), Thrown(1), Later(1)) }"
    )
    assertEquals(found.filter(_.rule == Finding.Rule.BypassedFactory).map(_.node.name), Vector("Later"))
  }

  test("constructions outside the companion bypass a validating factory") {
    val found = findings(
      "Port.scala" ->
        "case class Port(number: Int)\nobject Port { def of(number: Int): Option[Port] = Option.when(number > 0)(new Port(number)) }",
      "Main.scala" -> "object Main {\n  val direct = Port(5)\n  val checked = Port.of(3)\n}"
    )
    assertFinding(found, "bypassed-factory", "1 of 2 constructions bypass Port.of", "Main.scala:2")
  }

  test("private constructors cannot be bypassed") {
    val found = findings(
      "Port.scala" ->
        "case class Port private (number: Int)\nobject Port { def of(number: Int): Option[Port] = Option.when(number > 0)(new Port(number)) }",
      "Main.scala" -> "object Main { val checked = Port.of(3) }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.BypassedFactory)
  }

  test("parts outside the vocabulary leave states undecided") {
    val found = findings(
      "Mixed.scala" ->
        "case class Mixed(label: String, value: Option[Int]) { require(label.startsWith(\"x\") || value.isDefined) }"
    )
    assertEquals(found, Vector.empty)
  }

  test("method preconditions over parameters describe sums like class invariants") {
    assertFinding(
      findings(
        "Harness.scala" -> """object Harness {
                             |  def run(name: String, toolkit: Option[String], image: Option[String]): Unit = {
                             |    require(toolkit.isEmpty || image.isEmpty, "set either toolkit or image")
                             |    println(name)
                             |  }
                             |}""".stripMargin
      ),
      "invariant-sum",
      "Harness.run(name, toolkit, image): the precondition rejects 1 of 4 states of (toolkit, image)"
    )
  }

  test("calls with literal arguments that break a precondition are violations") {
    assertFinding(
      findings(
        "Sizes.scala" -> "object Sizes { def checked(count: Int): Int = { require(count >= 0); count } }",
        "Main.scala"  -> "object Main {\n  val ok = Sizes.checked(1)\n  val bad = Sizes.checked(-1)\n}"
      ),
      "invariant-violation",
      "1 calls violate the precondition",
      "Main.scala:3"
    )
  }

  test("default argument getters and parsers are not validating factories") {
    val found = findings(
      "Settings.scala" ->
        """case class Settings(port: Int, next: Option[Settings] = None)
                            |object Settings { def parse(text: String): Option[Settings] = text.toIntOption.map(Settings(_)) }""".stripMargin,
      "Main.scala" -> "object Main { val settings = List(Settings(1), Settings(2, Some(Settings(3)))) }"
    )
    assertNoFinding(found)(_.rule == Finding.Rule.BypassedFactory)
  }

  test("violations only in tests are deliberate negative tests") {
    val found = findingsWithTests(
      Seq("Sizes.scala"      -> "object Sizes { def checked(count: Int): Int = { require(count >= 0); count } }"),
      Seq("SizesCheck.scala" -> "class SizesCheck { def rejects = Sizes.checked(-1) }")
    )
    assertFinding(found, "invariant-violation", "1 calls violate the precondition", "(all in tests)")(using
      Finding.Level.Info
    )
  }

  test("more than three violating sites are counted, not all listed") {
    val found = findings(
      "Sizes.scala" -> "object Sizes { def checked(count: Int): Int = { require(count >= 0); count } }",
      "Main.scala"  ->
        """object Main {
          |  val first = Sizes.checked(-1)
          |  val second = Sizes.checked(-2)
          |  val third = Sizes.checked(-3)
          |  val fourth = Sizes.checked(-4)
          |}""".stripMargin
    )
    assertFinding(found, "invariant-violation", "4 calls violate the precondition", "1 more")
  }

  test("a bound held in a constant val is read") {
    assertFinding(
      findings(
        "Limits.scala" ->
          """object Limits {
            |  final val Maximum = 10
            |  case class Bounded(count: Int) { require(count <= Maximum) }
            |}""".stripMargin,
        "Main.scala" -> "object Main { val ok = Limits.Bounded(10); val bad = Limits.Bounded(11) }"
      ),
      "invariant-violation",
      "Bounded: 1 constructions violate the invariant"
    )
  }

  test("constructions whose literal arguments break a relation between two fields are violations") {
    assertFinding(
      findings(
        "Span.scala" -> "case class Span(start: Int, end: Long) { require(start <= end) }",
        "Main.scala" -> "object Main {\n  val ok = Span(3, 5)\n  val empty = Span(3, 3)\n  val inverted = Span(5, 3)\n}"
      ),
      "invariant-violation",
      "Span: 1 constructions violate the invariant",
      "Main.scala:4"
    )
  }

  test("equality and inequality between two fields are decided as written") {
    val found = findings(
      "Pairs.scala" ->
        """case class Distinct(left: Int, right: Int) { require(left != right) }
          |case class Square(width: Double, height: Double) { require(width == height) }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val distinct = Distinct(1, 2)
          |  val same = Distinct(1, 1)
          |  val square = Square(2.5, 2.5)
          |  val oblong = Square(2.5, 3.5)
          |}""".stripMargin
    )
    assertFinding(found, "invariant-violation", "Distinct: 1 constructions violate the invariant", "Main.scala:3")
    assertFinding(found, "invariant-violation", "Square: 1 constructions violate the invariant", "Main.scala:5")
  }

  test("calls that break a relation between two parameters violate the precondition") {
    assertFinding(
      findings(
        "Ranges.scala" -> "object Ranges { def width(min: Int, max: Int): Int = { require(min < max); max - min } }",
        "Main.scala"   -> "object Main {\n  val ok = Ranges.width(1, 2)\n  val bad = Ranges.width(2, 2)\n}"
      ),
      "invariant-violation",
      "1 calls violate the precondition",
      "Main.scala:3"
    )
  }

  test("a relation with an unknown side, a computed side, or a Float against a Double is undecided") {
    val found = findings(
      "Spans.scala" ->
        """case class Span(start: Int, end: Int) { require(start <= end) }
          |case class Loose(start: Int, end: Int) { require(start <= end + 10) }
          |case class Mixed(narrow: Float, wide: Double) { require(narrow != wide) }""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  def span(n: Int) = Span(n, 3)
          |  val loose = Loose(5, 3)
          |  val mixed = Mixed(0.1f, 0.1)
          |}""".stripMargin
    )
    assertEquals(found, Vector.empty)
  }

  test("a leading guard that throws is a class invariant") {
    assertFinding(
      findings(
        "Size.scala" ->
          """case class Size(count: Int) {
            |  val doubled = count * 2
            |  if (count < 0) throw new IllegalArgumentException("count")
            |}""".stripMargin,
        "Main.scala" -> "object Main {\n  val ok = Size(1)\n  val bad = Size(-1)\n}"
      ),
      "invariant-violation",
      "Size: 1 constructions violate the invariant",
      "Main.scala:3"
    )
  }

  test("guards that throw any exception among the first statements of a method are its precondition") {
    assertFinding(
      findings(
        "Sizes.scala" ->
          """object Sizes {
            |  def span(count: Int, limit: Int): Int = {
            |    require(count >= 0)
            |    if (limit > 9) { throw new IllegalStateException("limit") }
            |    if (count > limit) throw new UnsupportedOperationException("count")
            |    limit - count
            |  }
            |}""".stripMargin,
        "Main.scala" ->
          """object Main {
            |  val ok = Sizes.span(1, 2)
            |  val large = Sizes.span(1, 10)
            |  val inverted = Sizes.span(3, 2)
            |}""".stripMargin
      ),
      "invariant-violation",
      "2 calls violate the precondition",
      "Main.scala:3",
      "Main.scala:4"
    )
  }

  test("a guard with an else, after other work, or that does more than throw is no precondition") {
    val found = findings(
      "Sizes.scala" ->
        """object Sizes {
          |  def branch(count: Int): Int = if (count < 0) throw new IllegalArgumentException() else count
          |  def late(count: Int): Int = {
          |    println(count)
          |    if (count < 0) throw new IllegalArgumentException()
          |    count
          |  }
          |  def bound(count: Int): Int = {
          |    val doubled = count * 2
          |    if (count < 0) throw new IllegalArgumentException()
          |    doubled
          |  }
          |  def logged(count: Int): Int = {
          |    if (count < 0) { println(count); throw new IllegalArgumentException() }
          |    count
          |  }
          |  def believed(count: Int): Int = { assert(count >= 0); count }
          |  def supposed(count: Int): Int = { assume(count >= 0); count }
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val all = List(Sizes.branch(-1), Sizes.late(-1), Sizes.bound(-1), Sizes.logged(-1))
          |  val checked = List(Sizes.believed(-1), Sizes.supposed(-1))
          |}""".stripMargin
    )
    assertEquals(found, Vector.empty)
  }

  test("a guard of a method that an override can replace, or of one probe, is no precondition") {
    val found = findings(
      "Sizes.scala" ->
        """class Open {
          |  def checked(count: Int): Int = { if (count < 0) throw new IllegalArgumentException(); count }
          |}
          |object Closed extends Open {
          |  override def checked(count: Int): Int = { if (count < 1) throw new IllegalArgumentException(); count }
          |}
          |object Probes {
          |  def get(value: Option[Int]): Int = { if (value.isEmpty) throw new IllegalArgumentException(); value.get }
          |  def run(done: Boolean): Unit = if (done) throw new IllegalStateException()
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val all = List(new Open().checked(-1), Closed.checked(0))
          |  val probed = List(Probes.get(None), Probes.run(true))
          |}""".stripMargin
    )
    assertEquals(found, Vector.empty)
  }

  test("an enum case and a related pair held in vals are read at a site") {
    val found = findings(
      "Limits.scala" ->
        """object Limits {
          |  enum Mode { case Fast, Safe }
          |  val Default: Mode = Mode.Fast
          |  val Low: Int      = 3
          |  val High: Int     = 5
          |  case class Engine(mode: Mode) { require(mode != Mode.Fast) }
          |  case class Span(start: Int, end: Int) { require(start <= end) }
          |}""".stripMargin,
      "Main.scala" ->
        """object Main {
          |  val engine   = Limits.Engine(Limits.Default)
          |  val inverted = Limits.Span(Limits.High, Limits.Low)
          |  val ordered  = Limits.Span(Limits.Low, Limits.High)
          |}""".stripMargin
    )
    assertFinding(found, "invariant-violation", "Engine: 1 constructions violate the invariant", "Main.scala:2")
    assertFinding(found, "invariant-violation", "Span: 1 constructions violate the invariant", "Main.scala:3")
  }

  test("a literal held in an unannotated val is read at a site") {
    assertFinding(
      findings(
        "Limits.scala" ->
          """object Limits {
            |  val Zero = 0
            |  case class Window(size: Int) { require(size > 0) }
            |}""".stripMargin,
        "Main.scala" -> "object Main { val bad = Limits.Window(Limits.Zero) }"
      ),
      "invariant-violation",
      "Window: 1 constructions violate the invariant"
    )
  }

  test("an expression over a constant val stays undecided") {
    val found = findings(
      "Limits.scala" ->
        """object Limits {
          |  val Maximum = 10
          |  case class Window(size: Int) { require(size > 0) }
          |}""".stripMargin,
      "Main.scala" -> "object Main { val bad = Limits.Window(Limits.Maximum - 10) }"
    )
    assertNoFinding(found)(_.rule.id == "invariant-violation")
  }

  test("a literal held in a val of another module is read at a site") {
    assertFinding(
      findingsWithDependencies(
        Seq(
          "Main.scala" ->
            """case class Window(size: Int) { require(size > 0) }
              |object Main {
              |  val literal = Window(0)
              |  val held    = Window(Limits.Zero)
              |}""".stripMargin
        ),
        Seq("Limits.scala" -> "object Limits { val Zero = 0 }")
      ),
      "invariant-violation",
      "Window: 2 constructions violate the invariant"
    )
  }

  test("a flag held in an unannotated val is read at a site") {
    assertFinding(
      findings(
        "Limits.scala" -> "object Limits { val Off = false }",
        "Main.scala"   ->
          """case class Toggle(enabled: Boolean) { require(enabled) }
            |object Main {
            |  val literal = Toggle(false)
            |  val held    = Toggle(Limits.Off)
            |}""".stripMargin
      ),
      "invariant-violation",
      "Toggle: 2 constructions violate the invariant"
    )
  }

  test("a var read at a site stays undecided") {
    val found = findings(
      "Limits.scala" ->
        """object Limits {
          |  var Zero = 0
          |  case class Window(size: Int) { require(size > 0) }
          |}""".stripMargin,
      "Main.scala" -> "object Main { val bad = Limits.Window(Limits.Zero) }"
    )
    assertNoFinding(found)(_.rule.id == "invariant-violation")
  }

  test("a val a subtype may override stays undecided") {
    val found = findings(
      "Limits.scala" ->
        """trait Bounds { val Zero = 0 }
          |object Limits extends Bounds {
          |  case class Window(size: Int) { require(size > 0) }
          |}""".stripMargin,
      "Main.scala" -> "object Main { val bad = Limits.Window(Limits.Zero) }"
    )
    assertNoFinding(found)(_.rule.id == "invariant-violation")
  }

  test("the state space a decomposition enumerates is capped") {
    def flags(names: String)   = names.map(letter => s"$letter: Boolean").mkString(", ")
    def rejects(names: String) = names.map(letter => s"$letter == false").mkString(" || ")
    val letters                = "abcdefghijklm"
    val found                  = findings(
      "Bits.scala" ->
        s"""case class Small(${flags(letters.take(12))}) {
           |  require(${rejects(letters.take(12))})
           |}
           |case class Big(${flags(letters)}) {
           |  require(${rejects(letters)})
           |}""".stripMargin
    )
    assertFinding(found, "invariant-sum", "Small: the invariant rejects 1 of 4096 states")
    assertNoFinding(found)(_.detail.startsWith("Big:"))
  }
}
