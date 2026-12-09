package net.kurobako.bonsai.analysis

class RepetitionsSuite extends AnalysisSuite {
  private def findings(main: Seq[(String, String)], test: Seq[(String, String)] = Nil): Vector[Finding] =
    Report
      .findings(extract(main, test))
      .filter(finding => finding.rule.id == "repeated-construction" || finding.rule.id == "repeated-expression")

  private def construction(count: Int, args: String): String = (1 to count).map(i =>
    s"  def build$i(value: Int): Row = Row($args)"
  ).mkString(
    "case class Row(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)\nobject Rows {\n",
    "\n",
    "\n}"
  )

  private val constructionArgs = "a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8"

  test("a wide case class built at three sites that name every field, most of them the same, is reported") {
    val found = findings(Seq("Row.scala" -> construction(3, constructionArgs)))
    assertEquals(found.map(_.rule.id), Vector("repeated-construction"))
    assertFinding(found, "repeated-construction", "Row", "3 sites", "8 fields", "7 of them", "a, b, d, e, f, g, h")
  }

  test("a wide case class built at only two sites is left alone") {
    assertEquals(findings(Seq("Row.scala" -> construction(2, constructionArgs))), Vector.empty)
  }

  test("a class narrower than eight fields is left alone") {
    val source =
      """case class Thin(a: Int, b: Int, c: Int, d: Int)
        |object Thins {
        |  def one(value: Int): Thin = Thin(a = 1, b = 2, c = value, d = 4)
        |  def two(value: Int): Thin = Thin(a = 1, b = 2, c = value, d = 4)
        |  def three(value: Int): Thin = Thin(a = 1, b = 2, c = value, d = 4)
        |}""".stripMargin
    assertEquals(findings(Seq("Thin.scala" -> source)), Vector.empty)
  }

  test(
    "a site that passes an argument positionally is not counted, and a class with too few named sites is left alone"
  ) {
    val positional =
      """case class Row(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)
        |object Rows {
        |  def one(value: Int): Row = Row(1, 2, value, 4, 5, 6, 7, 8)
        |  def two(value: Int): Row = Row(1, 2, value, 4, 5, 6, 7, 8)
        |  def three(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |}""".stripMargin
    assertEquals(findings(Seq("Row.scala" -> positional)), Vector.empty)
  }

  test("a wide case class whose fields vary too much is left alone") {
    val varying = "a = 1, b = 2, c = value, d = value, e = value, f = value, g = value, h = value"
    assertEquals(findings(Seq("Row.scala" -> construction(3, varying))), Vector.empty)
  }

  test("exactly half of the fields being the same is enough") {
    val half = "a = 1, b = 2, c = 3, d = 4, e = value, f = value, g = value, h = value"
    assertFinding(findings(Seq("Row.scala" -> construction(3, half))), "repeated-construction", "4 of them")
  }

  test("a site that leaves an argument to its default is not counted") {
    val source =
      """case class Row(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int = 8)
        |object Rows {
        |  def one(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7)
        |  def two(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7)
        |  def three(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7)
        |}""".stripMargin
    assertEquals(findings(Seq("Row.scala" -> source)), Vector.empty)
  }

  test("constructions in test code do not count towards the sites of a production finding") {
    val source =
      """case class Row(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)
        |object Rows {
        |  def one(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |  def two(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |}""".stripMargin
    val tests =
      """object RowTests {
        |  def one(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |  def two(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |  def three(value: Int): Row = Row(a = 1, b = 2, c = value, d = 4, e = 5, f = 6, g = 7, h = 8)
        |}""".stripMargin
    assertEquals(findings(Seq("Row.scala" -> source), Seq("RowTests.scala" -> tests)), Vector.empty)
  }

  test("an interpolation built from a lambda's parameter is not a closed expression") {
    val methods = (1 to 5).map(i =>
      s"  def show$i(fields: List[Field]): List[String] = fields.map(field => s\"$${field.name}: $${field.shape}\")"
    ).mkString("case class Field(name: String, shape: Int)\nobject Demo {\n", "\n", "\n}")
    assertEquals(findings(Seq("Demo.scala" -> methods)), Vector.empty)
  }

  private def repeated(count: Int): String = (1 to count).map(i =>
    s"  val time$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
  ).mkString("object Times {\n", "\n", "\n}")

  test("a closed expression written at five sites in one module is reported once, with its sites") {
    val found = findings(Seq("Times.scala" -> repeated(5)))
    assertEquals(found.map(_.rule.id), Vector("repeated-expression"))
    assertFinding(found, "repeated-expression", "ofEpochMilli", "5 sites", "1 file", "name it once")
  }

  test("a closed expression written at four sites is left alone") {
    assertEquals(findings(Seq("Times.scala" -> repeated(4))), Vector.empty)
  }

  test("an expression referring to a local value is not closed, so it is left alone") {
    val source = (1 to 5).map(i =>
      s"  def time$i(millis: Long): Long = java.time.Instant.ofEpochMilli(millis + 1).toEpochMilli"
    ).mkString("object Times {\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> source)), Vector.empty)
  }

  test("an expression referring to a member of the build is not closed, so it is left alone") {
    val source = (1 to 5).map(i =>
      s"  val time$i: Long = java.time.Instant.ofEpochMilli(Times.base + 1).toEpochMilli"
    ).mkString("object Times {\n  val base: Long = 1\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> source)), Vector.empty)
  }

  test("main and test sources are counted apart, so three of each are not five") {
    val main = (1 to 3).map(i =>
      s"  val time$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    )
      .mkString("object Times {\n", "\n", "\n}")
    val test = (1 to 3).map(i =>
      s"  val time$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    )
      .mkString("object TimeTests {\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> main), Seq("TimeTests.scala" -> test)), Vector.empty)
  }

  test("test sources are checked too, and their findings are information") {
    val test = (1 to 5).map(i =>
      s"  val time$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    )
      .mkString("object TimeTests {\n", "\n", "\n}")
    val found = findings(Nil, Seq("TimeTests.scala" -> test))
    assertEquals(found.map(_.rule.id), Vector("repeated-expression"))
    assertEquals(found.map(_.level), Vector(Finding.Level.Info))
  }

  test("an expression without a call, or with only a trivial literal, is left alone") {
    val calls = (1 to 5).map(i => s"  val time$i: Long = 1_700_000_000_000L").mkString("object Times {\n", "\n", "\n}")
    val trivial = (1 to 5).map(i => s"  val time$i: Long = java.time.Instant.ofEpochMilli(0).toEpochMilli")
      .mkString("object Times {\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> calls)), Vector.empty)
    assertEquals(findings(Seq("Times.scala" -> trivial)), Vector.empty)
  }

  test("the largest closed expression at a site is reported, not its parts") {
    val source = (1 to 5).map(i =>
      s"  val time$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    ).mkString("object Times {\n", "\n", "\n}")
    val found = findings(Seq("Times.scala" -> source))
    assertEquals(found.size, 1)
    assert(found.head.detail.contains("toEpochMilli"), found.head.detail)
  }

  test("a repeated expression lists up to three other sites") {
    val found = findings(Seq("Times.scala" -> repeated(5)))
    assertEquals(found.size, 1)
    assert(found.head.detail.contains("1 more"), found.head.detail)
  }

  test("a repeated expression counts the files it spans") {
    val first = (1 to 3).map(i =>
      s"  val early$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    )
      .mkString("object Early {\n", "\n", "\n}")
    val second = (1 to 2).map(i =>
      s"  val late$i: Long = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).toEpochMilli"
    )
      .mkString("object Late {\n", "\n", "\n}")
    assertFinding(
      findings(Seq("Early.scala" -> first, "Late.scala" -> second)),
      "repeated-expression",
      "5 sites",
      "2 files"
    )
  }

  test("a lambda's parameter counts alike wherever the lambda is written") {
    val source = (1 to 5).map(i => s"  val time$i: Int = List(1).map(x => x + 1_700_000_000).sum")
      .mkString("object Times {\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> source)).map(_.rule.id), Vector("repeated-expression"))
  }

  test("an expression written in an annotation is left alone") {
    val source = (1 to 5).map(i =>
      s"""  @SuppressWarnings(Array("demo")) val time$i: Long = $i"""
    ).mkString("object Times {\n", "\n", "\n}")
    assertEquals(findings(Seq("Times.scala" -> source)), Vector.empty)
  }

  test("an expression left to a default argument of a synthetic method is left alone") {
    val source = (1 to 5).map(i =>
      s"case class C$i(x: Int = java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1).getNano)"
    ).mkString("object Defaults {\n  ", "\n  ", "\n}")
    assertEquals(findings(Seq("Defaults.scala" -> source)), Vector.empty)
  }

  test("a long closed expression is reported with its text cut") {
    val long = "java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1)" + ".plusSeconds(1)".repeat(8)
    assert(long.length > 120, long.length)
    val source = (1 to 5).map(i => s"  val time$i: Long = $long.toEpochMilli").mkString("object Times {\n", "\n", "\n}")
    val found  = findings(Seq("Times.scala" -> source))
    assertEquals(found.size, 1)
    assertEquals(found.head.detail.take(123), long.take(120) + "...")
  }

  test("a deeply nested expression is walked once") {
    val depth  = 1000
    val nested = (1 to depth).foldLeft("java.time.Instant.ofEpochMilli(1_700_000_000_000L + 1)")((inner, _) =>
      s"$inner.plusSeconds(1)"
    )
    val source = (1 to 12).map(i => s"  val time$i: Long = $nested.toEpochMilli").mkString(
      "object Times {\n",
      "\n",
      "\n}"
    )
    val started = java.time.Instant.now()
    val found   = findings(Seq("Times.scala" -> source))
    val elapsed = java.time.Duration.between(started, java.time.Instant.now()).toMillis
    println(s"deep nesting $depth took $elapsed ms")
    assertEquals(found.size, 1)
  }
}
