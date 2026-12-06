package net.kurobako.bonsai.analysis

import java.nio.file.Path
import net.kurobako.bonsai.testing.*

/** Builds of a `shared` module that `frontend` and `backend` depend on. */
class DownstreamSuite extends AnalysisSuite {

  private val Sparkline =
    """package charts
      |
      |object Sparkline {
      |  val Width: Double  = 240.0
      |  val Height: Double = 36.0
      |
      |  def y(value: Double): Double = Height - value / 100.0 * Height
      |
      |  def points(values: List[Double]): String =
      |    values.zipWithIndex.map((v, i) => s"${decimal(i * Width / values.size)},${decimal(y(v))}").mkString(" ")
      |
      |  def decimal(value: Double): String = (math.round(value * 10.0) / 10.0).toString
      |}""".stripMargin

  private val Page =
    """package web
      |
      |import charts.Sparkline
      |
      |@main def page(): Unit = println(s"${Sparkline.Width} ${Sparkline.points(List(1.0, 2.0))}")""".stripMargin

  private val Check =
    "package app\n\n@main def sparklineCheck(): Unit = assert(charts.Sparkline.y(0.0) == charts.Sparkline.Height)"

  private val Idle = "package app\n\nobject Main { def run(): Unit = println(1) }"

  private def main(body: String): Seq[(String, String)] =
    Seq("Main.scala" -> s"package app\n\nobject Main { def run(): Unit = println($body) }")

  private def build(
      shared: Seq[(String, String)],
      frontend: Seq[(String, String)] = Nil,
      backend: Seq[(String, String)] = Nil,
      backendTests: Seq[(String, String)] = Nil,
      libraries: Set[String] = Set.empty
  ): Vector[String] =
    Scratch.using("bonsai-") { directory =>
      def module(name: String, sources: Seq[(String, String)], scope: Output.Scope, extra: Vector[Path]) = {
        val root = directory.resolve(s"$name-${scope.id}")
        val out  = compile(root, sources, extra)
        Output(name, scope, out) -> sources.map((file, _) => Output(name, scope, root.resolve(file)))
      }
      val (core, coreSources)    = module("shared", shared, Output.Scope.Main, Vector.empty)
      val (front, frontSources)  = module("frontend", frontend, Output.Scope.Main, Vector(core.path))
      val (back, backSources)    = module("backend", backend, Output.Scope.Main, Vector(core.path))
      val (checks, checkSources) = module("backend", backendTests, Output.Scope.Test, Vector(back.path, core.path))
      val outputs                = Vector(core, front, back, checks)
      val whole                  = Manifest(
        outputs,
        scoped(outputs.map(_.module).distinct.map(_ -> classpath).toMap),
        libraries,
        sources = (coreSources ++ frontSources ++ backSources ++ checkSources).toVector,
        jdk = targetJdk,
        dependencies = Map("frontend" -> Set("shared"), "backend" -> Set("shared"))
      )
      val result = Extraction.read(whole, GeneratedSources).fold(errors => fail(errors.mkString("\n")), identity)
      assertEquals(result.problems, Vector.empty)
      Downstream.findings(result.structures, result.members, result.graph).collect {
        case finding if finding.rule == Finding.Rule.DownstreamOnly => finding.detail
      }.sorted
    }

  test(
    "the members of a shared object that only one module reaches in production move, those another module calls stay"
  ) {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      frontend = Seq("Page.scala" -> Page),
      backend = main("charts.Sparkline.decimal(1.0)"),
      backendTests = Seq("SparklineCheck.scala" -> Check)
    )
    assertEquals(
      found,
      Vector(
        "Sparkline.Width, Height, y and points in shared are used in production only by frontend, directly or " +
          "through each other; move them to frontend, with the tests that use them"
      )
    )
  }

  test("an object that only one module uses in production moves whole, with the tests that use it") {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      frontend = Seq("Page.scala" -> Page),
      backend = Seq("Main.scala" -> Idle),
      backendTests = Seq("SparklineCheck.scala" -> Check)
    )
    assertEquals(
      found,
      Vector(
        "Sparkline in shared is used in production only by frontend; move it to frontend, with the tests that use it"
      )
    )
  }

  test("a generated object that only one module uses in production moves like any other") {
    val found = build(shared = Seq("src/generated/Sparkline.scala" -> Sparkline), frontend = Seq("Page.scala" -> Page))
    assertEquals(found, Vector("Sparkline in shared is used in production only by frontend; move it to frontend"))
  }

  test("an object that no test uses moves on its own") {
    val found = build(shared = Seq("Sparkline.scala" -> Sparkline), frontend = Seq("Page.scala" -> Page))
    assertEquals(found, Vector("Sparkline in shared is used in production only by frontend; move it to frontend"))
  }

  test("a definition that both downstream modules use in production stays where it is") {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      frontend = Seq("Page.scala" -> Page),
      backend = main("charts.Sparkline.points(List(1.0))")
    )
    assertEquals(found, Vector.empty)
  }

  test("a member that a member staying in its module also reads stays, and what only the others read moves") {
    val found = build(
      shared = Seq(
        "Gauge.scala" ->
          """package charts
            |
            |object Gauge {
            |  val Width: Double = 240.0
            |  def points(values: List[Double]): String = values.map(_ * Width).mkString(" ")
            |  def describe: String = s"width $Width"
            |}""".stripMargin
      ),
      frontend = Seq("Page.scala" -> "package web\n\nobject Page { def go: String = charts.Gauge.points(List(1.0)) }"),
      backend = main("charts.Gauge.describe")
    )
    assertEquals(
      found,
      Vector(
        "Gauge.describe in shared is used in production only by backend; move it to backend",
        "Gauge.points in shared is used in production only by frontend; move it to frontend"
      )
    )
  }

  test("a member that reads a private helper of its object cannot move without it, so it stays") {
    val found = build(
      shared = Seq(
        "Gauge.scala" ->
          """package charts
            |
            |object Gauge {
            |  private val Scale: Double = 2.0
            |  def points(values: List[Double]): String = values.map(_ * Scale).mkString(" ")
            |  def describe: String = "gauge"
            |}""".stripMargin
      ),
      frontend = Seq("Page.scala" -> "package web\n\nobject Page { def go: String = charts.Gauge.points(List(1.0)) }"),
      backend = main("charts.Gauge.describe")
    )
    assertEquals(found, Vector("Gauge.describe in shared is used in production only by backend; move it to backend"))
  }

  test("overloads are judged apart, and named by their parameters") {
    val found = build(
      shared = Seq(
        "Gauge.scala" ->
          """package charts
            |
            |object Gauge {
            |  def scale(value: Double): Double = value * 2.0
            |  def scale(value: Double, factor: Double): Double = value * factor
            |}""".stripMargin
      ),
      frontend = Seq("Page.scala" -> "package web\n\nobject Page { def go: Double = charts.Gauge.scale(1.0) }"),
      backend = main("charts.Gauge.scale(1.0, 3.0)")
    )
    assertEquals(
      found,
      Vector(
        "Gauge.scale(Double) in shared is used in production only by frontend; move it to frontend",
        "Gauge.scale(Double, Double) in shared is used in production only by backend; move it to backend"
      )
    )
  }

  test("an object used by another that moves with it moves too, whole") {
    val found = build(
      shared = Seq(
        "Sparkline.scala" -> Sparkline,
        "Axis.scala"      -> "package charts\n\nobject Axis { def top: Double = Sparkline.Height }"
      ),
      backend = main("charts.Axis.top")
    )
    assertEquals(
      found,
      Vector(
        "Axis in shared is used in production only by backend; move it to backend",
        "Sparkline in shared is used in production only by backend; move it to backend"
      )
    )
  }

  test("an object that one staying in its module uses stays, whichever modules use that one") {
    val found = build(
      shared = Seq(
        "Sparkline.scala" -> Sparkline,
        "Report.scala"    -> "package charts\n\nobject Report { def show: String = Sparkline.points(List(1.0)) }"
      ),
      frontend = Seq("Page.scala" -> "package web\n\nobject Page { def go: String = charts.Report.show }"),
      backend = main("charts.Report.show")
    )
    assertEquals(found, Vector.empty)
  }

  test("definitions that only read each other, with no user, are not reported") {
    val found =
      build(shared = Seq("Loop.scala" -> "package charts\n\nobject Loop {\n  def a: Int = b\n  def b: Int = a\n}"))
    assertEquals(found, Vector.empty)
  }

  test("a definition that only tests use is left to the rules about test code") {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      backend = Seq("Main.scala" -> Idle),
      backendTests = Seq("SparklineCheck.scala" -> Check)
    )
    assertEquals(found, Vector.empty)
  }

  test("a definition of a library module is used by builds outside this one") {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      frontend = Seq("Page.scala" -> Page),
      libraries = Set("shared")
    )
    assertEquals(found, Vector.empty)
  }

  test("an entry point of a shared module stays where it is") {
    val found = build(
      shared = Seq(
        "Sparkline.scala" -> Sparkline,
        "Tool.scala"      -> "package charts\n\n@main def tool(): Unit = println(Sparkline.Width)"
      ),
      frontend = Seq("Page.scala" -> Page)
    )
    assertEquals(found.filter(_.contains("tool")), Vector.empty)
  }

  test("a generated source of another module counts as a user") {
    val found = build(
      shared = Seq("Sparkline.scala" -> Sparkline),
      frontend = Seq("Page.scala" -> Page),
      backend = Seq(
        "src/generated/Chart.scala" -> "package app\n\nobject Chart { def width: Double = charts.Sparkline.Width }"
      )
    )
    assertEquals(
      found,
      Vector(
        "Sparkline.Height, y, points and decimal in shared are used in production only by frontend, directly or " +
          "through each other; move them to frontend"
      )
    )
  }
}
