package net.kurobako.bonsai.analysis

class CaseParametersSuite extends AnalysisSuite {
  private def findings(result: Extraction.Result): Vector[Finding] =
    CaseParameters.findings(result.caseParameters, result.graph.nodes)

  private val Colour = "Colour.scala" -> "enum Colour { case Red, Green, Blue }"

  test("parameters named after the cases of an enum and built from them are reported, with the cases missing") {
    val found = findings(extract(Seq(
      Colour,
      "Provider.scala" -> "enum Provider { case Claude, OpenCode }",
      "Health.scala"   ->
        """import Colour.Red
          |case class Health(redDetected: Boolean, greenDetected: Boolean)
          |case class Totals(redTotal: Int, greenTotal: Int, blueTotal: Int)
          |case class Paths(claudePath: String, openCodePath: String, name: String)
          |object Healths {
          |  def health(found: Set[Colour]): Health =
          |    Health(redDetected = found(Red), greenDetected = found(Colour.Green))
          |  def totals(count: Colour => Int): Totals = {
          |    val green = count(Colour.Green)
          |    Totals(blueTotal = count(Colour.Blue), redTotal = count(Colour.Red), greenTotal = green)
          |  }
          |  def kept(totals: Totals): Totals = totals.copy(redTotal = totals.redTotal)
          |  def one(totals: Totals, count: Colour => Int): Totals = totals.copy(blueTotal = count(Colour.Blue))
          |  def paths(of: Provider => String): Paths =
          |    new Paths(of(Provider.Claude), of(Provider.OpenCode), "paths")
          |}""".stripMargin
    )))
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        "Health: redDetected, greenDetected name the cases of Colour one by one, missing Blue; " +
          "a Set or Map keyed by Colour covers every case",
        "Paths: claudePath, openCodePath name the cases of Provider one by one; " +
          "a Set or Map keyed by Provider covers every case"
      )
    )
    assert(found.forall(finding =>
      finding.rule == Finding.Rule.ParameterPerCase && finding.level == Finding.Level.Warning
    ))
  }

  test("every construction has to pass each parameter something that refers to its case, and to no other") {
    val found = findings(extract(Seq(
      Colour,
      "Shapes.scala" ->
        """enum Shape {
          |  case Round
          |  case Flat(width: Int)
          |}
          |case class Named(redName: String, greenName: String)
          |case class Literal(redOn: Boolean, greenOn: Boolean)
          |case class Crossed(redSeen: Boolean, greenSeen: Boolean)
          |case class Both(redAny: Boolean, greenAny: Boolean)
          |case class Mixed(redCount: Int, greenLabel: String)
          |case class Typed(redSize: Int, greenSize: Long)
          |case class Single(redOnly: Int, other: Int)
          |case class Apart(redMin: Int, greenMax: Int)
          |case class Bare(red: Int, green: Int)
          |case class Defaulted(redLeft: Int = 0, greenLeft: Int = 0)
          |case class Copied(redTop: Int, greenTop: Int)
          |case class Parameterised(roundArea: Int, flatArea: Int)
          |case class Passed(redWide: Int, greenWide: Int)
          |case class Lower(redundant: Int, greenery: Int)
          |@SuppressWarnings(Array("bonsai:parameter-per-case"))
          |case class Quiet(redKept: Int, greenKept: Int)
          |object Shapes {
          |  def count(colour: Colour): Int = colour.ordinal
          |  def shape(value: Shape): Int = value.ordinal
          |  def run(flag: Boolean): List[Any] = List(
          |    Named("red", "green"),
          |    Literal(count(Colour.Red) > 0, count(Colour.Green) > 0),
          |    Literal(true, false),
          |    Crossed(count(Colour.Green) > 0, count(Colour.Red) > 0),
          |    Both(count(Colour.Red) > count(Colour.Green), count(Colour.Green) > 0),
          |    Mixed(count(Colour.Red), Colour.Green.toString),
          |    Typed(count(Colour.Red), count(Colour.Green)),
          |    Single(count(Colour.Red), count(Colour.Green)),
          |    Apart(count(Colour.Red), count(Colour.Green)),
          |    Bare(count(Colour.Red), count(Colour.Green)),
          |    Defaulted(count(Colour.Red), count(Colour.Green)),
          |    Defaulted(redLeft = count(Colour.Red)),
          |    Copied(count(Colour.Red), count(Colour.Green)).copy(redTop = 1),
          |    Parameterised(shape(Shape.Round), shape(Shape.Round)),
          |    Passed(count(Colour.Red), count(Colour.Green)),
          |    List((1, 2)).map(Passed(_, _)),
          |    Lower(count(Colour.Red), count(Colour.Green)),
          |    Quiet(count(Colour.Red), count(Colour.Green))
          |  )
          |}""".stripMargin
    )))
    assertEquals(found.filterNot(finding => finding.suppressedBy(finding.suppressed)).map(_.detail), Vector.empty)
  }

  test("parameters of a type a library publishes are its API, and constructions in tests alone are information") {
    val sources = Seq(
      Colour,
      "Totals.scala" -> "case class Totals(redTotal: Int, greenTotal: Int)"
    )
    val built = Seq(
      "TotalsCheck.scala" ->
        "object TotalsCheck { def run: Totals = Totals(Colour.Red.ordinal, Colour.Green.ordinal) }"
    )
    assertFinding(findings(extract(sources, built)), "parameter-per-case", "Totals: redTotal, greenTotal")(using
      Finding.Level.Info
    )
    assertEquals(findings(extract(sources, built, libraries = Set("m"))), Vector.empty[Finding])
  }
}
