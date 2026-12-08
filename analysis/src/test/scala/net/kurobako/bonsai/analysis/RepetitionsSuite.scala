package net.kurobako.bonsai.analysis

class RepetitionsSuite extends AnalysisSuite {
  private def findings(main: Seq[(String, String)], test: Seq[(String, String)] = Nil): Vector[Finding] =
    Report.findings(extract(main, test)).filter(_.rule.id == "repeated-construction")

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
}
