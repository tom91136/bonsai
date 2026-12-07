package net.kurobako.bonsai.analysis

class TuplesSuite extends AnalysisSuite {
  private def findings(
      main: Seq[(String, String)],
      test: Seq[(String, String)] = Nil,
      libraries: Set[String] = Set.empty
  ): Vector[Finding] = {
    val result = extract(main, test, libraries = libraries)
    Report.findings(result).filter(_.rule.id == "unread-tuple-element")
  }

  private val Effect =
    "cats/effect/IO.scala" ->
      """package cats.effect
        |final class IO[A](val value: A) {
        |  def map[B](f: A => B): IO[B] = IO(f(value))
        |  def flatMap[B](f: A => IO[B]): IO[B] = f(value)
        |  def >>[B](that: => IO[B]): IO[B] = that
        |}
        |object IO {
        |  def apply[A](value: A): IO[A] = new IO(value)
        |  def pure[A](value: A): IO[A] = IO(value)
        |}""".stripMargin

  private val Source =
    "Source.scala" ->
      """package pixiv
        |import cats.effect.IO
        |trait Source {
        |  def fetch(endpoint: String, input: String): IO[(String, Either[String, String])]
        |}
        |object Source {
        |  def apply(): Source = null
        |}""".stripMargin

  test("a slot of a tuple inside an effect that every caller drops") {
    val found = findings(
      Seq(
        Effect,
        Source,
        "Upstream.scala" ->
          """package pixiv
            |import cats.effect.IO
            |object Upstream {
            |  private def pace: IO[Unit] = IO.pure(())
            |  def text(endpoint: String): String = endpoint
            |  def app(source: Source, input: String): IO[Either[String, String]] =
            |    pace >> source.fetch(text("app"), input).map(_._2)
            |  def html(source: Source, input: String): IO[Either[String, String]] =
            |    pace >> source.fetch(text("html"), input).map(_._2)
            |}""".stripMargin
      )
    )
    assertFinding(found, "unread-tuple-element", "Source.fetch(endpoint, input)", "1st element", "2 production calls")
  }

  test("a bare tuple whose first element no caller reads") {
    val found = findings(
      Seq(
        "Pair.scala" ->
          """object Pair {
            |  def pair(): (Int, String) = (1, "a")
            |  def first: Int = pair()._1
            |  def again: Int = pair()._1
            |}""".stripMargin
      )
    )
    assertFinding(found, "unread-tuple-element", "Pair.pair()", "2nd element")
  }

  test("a tuple read one element per call site has no slot to report") {
    val found = findings(
      Seq(
        "Archive.scala" ->
          """object Archive {
            |  def origin(node: Int): (Option[Long], Option[Long]) = (Some(node.toLong), None)
            |  def author(node: Int): Option[Long] = origin(node)._1
            |  def series(node: Int): Option[Long] = origin(node)._2
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple passed on whole reads every slot") {
    val found = findings(
      Seq(
        "Whole.scala" ->
          """object Whole {
            |  def pair(): (Int, String) = (1, "a")
            |  def keyed(pair: (Int, String)): String = pair._2
            |  def use: String = keyed(pair())
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple handed to a polymorphic helper reads every slot") {
    val found = findings(
      Seq(
        "Tupled.scala" ->
          """object Tupled {
            |  def pair(): (String, Int) = ("a", 1)
            |  def map: Map[String, Int] = List(pair()).toMap
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple destructured into every element reads every slot") {
    val found = findings(
      Seq(
        "Both.scala" ->
          """object Both {
            |  def pair(): (Int, String) = (1, "a")
            |  def use: String = pair() match { case (number, text) => s"$number$text" }
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple inside an option read one element per call site has no slot to report") {
    val found = findings(
      Seq(
        "Lookup.scala" ->
          """object Lookup {
            |  def pair(key: String): Option[(Int, String)] = Some((key.length, key))
            |  def number(key: String): Option[Int] = pair(key).map(_._1)
            |  def text(key: String): Option[String] = pair(key).map(_._2)
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple inside a vector read one element per call site has no slot to report") {
    val found = findings(
      Seq(
        "Samples.scala" ->
          """object Samples {
            |  def pair(key: String): Vector[(Int, String)] = Vector((key.length, key))
            |  def number(key: String): Vector[Int] = pair(key).map(_._1)
            |  def text(key: String): Vector[String] = pair(key).map(_._2)
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a tuple on the right of an either whose first element no caller reads") {
    val found = findings(
      Seq(
        "Decode.scala" ->
          """object Decode {
            |  def pair(): Either[String, (Int, String)] = Right((1, "a"))
            |  def number: Either[String, Int] = pair().map(_._1)
            |  def again: Either[String, Int] = pair().map(_._1)
            |}""".stripMargin
      )
    )
    assertFinding(found, "unread-tuple-element", "Decode.pair()", "2nd element")
  }

  test("a tuple element only test call sites drop is left alone") {
    val found = findings(
      main = Seq(
        "Api.scala" ->
          """object Api {
            |  def pair(): (Int, String) = (1, "a")
            |}""".stripMargin
      ),
      test = Seq(
        "ApiSuite.scala" ->
          """object ApiSuite {
            |  def check: Int = Api.pair()._2.length
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a public method of a library is not judged by the call sites in its own build") {
    val found = findings(
      main = Seq(
        "Client.scala" ->
          """package lib
            |object Client {
            |  def pair(): (Int, String) = (1, "a")
            |  def use: Int = pair()._2.length
            |}""".stripMargin
      ),
      libraries = Set("m")
    )
    assertEquals(found, Vector.empty)
  }
}
