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

  test("a test suite's class body reads every tuple element") {
    val found = findings(
      main = Nil,
      test = Seq(
        "ArchiveSuite.scala" ->
          """class ArchiveSuite extends munit.FunSuite {
            |  def origin(node: Int): (Option[Long], Option[Long]) = (Some(node.toLong), None)
            |  test("one") { assertEquals(origin(1)._1, Some(1L)) }
            |  test("two") {
            |    val pair = origin(2)
            |    assertEquals(pair._1, Some(2L))
            |    assertEquals(pair._2, None)
            |  }
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  private def partly(main: Seq[(String, String)], test: Seq[(String, String)] = Nil): Vector[Finding] =
    Report.findings(extract(main, test)).filter(_.rule.id == "partly-read-result")

  test("partly-read-result: a case-class result whose callers read only some fields") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def other(value: Row): Int = value.dropped
            |  def first: String = row().name
            |  def second: Int = row().kept
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first; Query.second; Query.other(Query.Row("x", 1, 2)) } }""".stripMargin
      )
    )
    assertFinding(found, "partly-read-result", "Query.row()", "name, kept", "Row", "dropped")
  }

  test("partly-read-result: a case-class result one call site passes on whole is left alone") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def other(value: Row): Int = value.dropped
            |  def first: String = row().name
            |  def whole: Row = row()
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first; Query.whole; Query.other(Query.Row("x", 1, 2)) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a case-class result every field of which some caller reads is left alone") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def first: String = row().name
            |  def second: Int = row().kept
            |  def third: Int = row().dropped
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first; Query.second; Query.third } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a field unread-field reports for the whole class is not reported again") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def first: String = row().name
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a case-class result a caller matches on is left alone") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def other(value: Row): Int = value.dropped
            |  def first: String = row() match { case Row(name, _, _) => name }
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first; Query.other(Query.Row("x", 1, 2)) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a case-class result inside an effect whose callers read only some fields") {
    val found = partly(
      Seq(
        Effect,
        "Query.scala" ->
          """import cats.effect.IO
            |object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): IO[Row] = IO(Row("a", 1, 2))
            |  def other(value: Row): Int = value.dropped
            |  def first: IO[String] = row().map(_.name)
            |  def second: IO[Int] = row().map(_.kept)
            |}
            |object Main { def main(args: Array[String]): Unit = { Query.first; Query.second; Query.other(Query.Row("x", 1, 2)) } }""".stripMargin
      )
    )
    assertFinding(found, "partly-read-result", "Query.row()", "name, kept", "Row", "dropped")
  }

  test("partly-read-result: a test suite's class body is test code throughout") {
    val found = partly(
      main = Nil,
      test = Seq(
        "DevirtualiseSuite.scala" ->
          """class DevirtualiseSuite extends munit.FunSuite {
            |  case class Run(out: Long, message: String)
            |  private def run(tag: Int): Run = Run(tag.toLong, "m")
            |  test("one") { assertEquals(run(1).out, 1L) }
            |  test("two") {
            |    val r = run(2)
            |    assertEquals(r.out, 2L)
            |    assert(r.message.contains("m"))
            |  }
            |}""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a production object's class body still counts as production") {
    val found = partly(
      Seq(
        "Query.scala" ->
          """object Query {
            |  case class Row(name: String, kept: Int, dropped: Int)
            |  def row(): Row = Row("a", 1, 2)
            |  def other(value: Row): Int = value.dropped
            |  println(row().name)
            |  println(row().kept)
            |}""".stripMargin
      )
    )
    assertFinding(found, "partly-read-result", "Query.row()", "name, kept", "Row", "dropped")
  }

  test("partly-read-result: a method that only returns an existing value is left alone") {
    val found = partly(
      Seq(
        "Loops.scala" ->
          """object Loops {
            |  case class Loop(head: Int, exit: Int, cont: Int)
            |  def innermost(loops: List[Loop]): Loop =
            |    loops.headOption.getOrElse(throw IllegalStateException("none"))
            |  def other(value: Loop): Int = value.exit + value.cont
            |  def first: Int = innermost(List(Loop(1, 2, 3))).head
            |}
            |object Main { def main(args: Array[String]): Unit = { Loops.first; Loops.other(Loops.Loop(0, 0, 0)) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("partly-read-result: a method that copies its result is still reported") {
    val found = partly(
      Seq(
        "Loops.scala" ->
          """object Loops {
            |  case class Loop(head: Int, exit: Int, cont: Int)
            |  def innermost(loops: List[Loop]): Loop = loops.head.copy(exit = 1)
            |  def other(value: Loop): Int = value.exit + value.cont
            |  def first: Int = innermost(List(Loop(1, 2, 3))).head
            |}
            |object Main { def main(args: Array[String]): Unit = { Loops.first; Loops.other(Loops.Loop(0, 0, 0)) } }""".stripMargin
      )
    )
    assertFinding(found, "partly-read-result", "Loops.innermost(loops)", "Loop", "exit, cont")
  }

  private def wrapped(main: Seq[(String, String)], test: Seq[(String, String)] = Nil): Vector[Finding] =
    Report.findings(extract(main, test)).filter(_.rule.id == "single-field-wrapper")

  test("single-field-wrapper: a one-field case class every use reads through its field") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String)
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertFinding(found, "single-field-wrapper", "Result", "outcome", "String")
  }

  test("single-field-wrapper: a one-field case class with another member is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String) { def text: String = outcome }
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class of two fields is not a wrapper") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String, key: Int)
            |  def pass(): Result = Result("ok", 1)
            |  def summary(): String = pass().outcome + pass().key
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class a use passes on whole is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String)
            |  def pass(): Result = Result("ok")
            |  val kept: Result = pass()
            |  def summary(): String = kept.outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class a pattern match examines is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String)
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass() match { case Result(outcome) => outcome }
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class with a given instance is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  trait Show[A]
            |  case class Result(outcome: String)
            |  given Show[Result] = new Show[Result] {}
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class that extends a trait is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  trait Named { def label: String = "named" }
            |  case class Result(outcome: String) extends Named
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class whose values cross two signatures is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String)
            |  def pass(): Result = Result("ok")
            |  def read(result: Result): String = result.outcome
            |  def summary(): String = read(pass())
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case class used as a type argument of a library call is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String)
            |  def pass(): Result = Result("ok")
            |  def all(): List[String] = List(pass()).map(_.outcome)
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.all()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field value class is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  case class Result(outcome: String) extends AnyVal
            |  def pass(): Result = Result("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("single-field-wrapper: a one-field case of a sealed type is left alone") {
    val found = wrapped(
      Seq(
        "Archiver.scala" ->
          """object Archiver {
            |  sealed trait Result
            |  case class Text(outcome: String) extends Result
            |  def pass(): Text = Text("ok")
            |  def summary(): String = pass().outcome
            |}
            |object Main { def main(args: Array[String]): Unit = { println(Archiver.summary()) } }""".stripMargin
      )
    )
    assertEquals(found, Vector.empty)
  }
}
