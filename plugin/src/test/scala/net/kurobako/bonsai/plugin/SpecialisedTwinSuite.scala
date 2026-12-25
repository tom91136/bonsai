package net.kurobako.bonsai.plugin

import munit.FunSuite

class SpecialisedTwinSuite extends FunSuite {
  private def found(source: String): List[String] =
    Warnings.tagged(Warnings.of(source), "specialised-twin")

  test("a method whose body is another's with a type parameter fixed") {
    val source = """object Lints {
                   |  final case class Box[A](value: A)
                   |  final case class Endpoint[-I, +O](run: I => O)
                   |  def twin[I](endpoint: Endpoint[I, String], input: I): Box[String] = Box(endpoint.run(input))
                   |  def general[I, O](endpoint: Endpoint[I, O], input: I): Box[O] = Box(endpoint.run(input))
                   |}""".stripMargin
    assertEquals(found(source), List("twin has the body of general with O fixed to String"))
  }

  test("a twin whose body is Nothing is not reported") {
    val source = """object Lints {
                   |  private def intrinsic: Nothing = throw AssertionError("illegal")
                   |  def update[A](xs: Array[A], i: Int, x: A): Unit = intrinsic
                   |  def update(xs: Array[Int], i: Int, x: Int): Unit = intrinsic
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("bodies of throw, ???, sys.error and a call returning Nothing are Nothing") {
    val source = """object Lints {
                   |  private def boom(message: String): Nothing = throw AssertionError(message)
                   |  def thrown[A](x: A): Unit = throw AssertionError("bad")
                   |  def thrown(x: Int): Unit = throw AssertionError("bad")
                   |  def undefined[A](x: A): Unit = ???
                   |  def undefined(x: Int): Unit = ???
                   |  def errored[A](x: A): Unit = sys.error("bad")
                   |  def errored(x: Int): Unit = sys.error("bad")
                   |  def called[A](x: A): Unit = boom("bad")
                   |  def called(x: Int): Unit = boom("bad")
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a twin that works and throws in one branch is still reported") {
    val source = """object Lints {
                   |  val flag: Boolean = true
                   |  def general[A](x: A): Int = if (flag) 1 else throw AssertionError("bad")
                   |  def twin(x: Int): Int = if (flag) 1 else throw AssertionError("bad")
                   |}""".stripMargin
    assertEquals(found(source), List("twin has the body of general with A fixed to Int"))
  }

  test("a context bound the fixed type satisfies keeps the pair") {
    val source = """object Lints {
                   |  trait Show[A]
                   |  given Show[String] with {}
                   |  def render[A](value: A): String = value.toString
                   |  def general[A: Show](value: A): String = render(value)
                   |  def twin(value: String): String = render(value)
                   |}""".stripMargin
    assertEquals(found(source), List("twin has the body of general with A fixed to String"))
  }

  test("evidence the general method passes on is the given the twin passes") {
    val source = """object Lints {
                   |  trait Show[A] { def show(value: A): String }
                   |  given Show[String] with { def show(value: String): String = value }
                   |  def render[A](value: A)(using shown: Show[A]): String = shown.show(value)
                   |  def general[A: Show](value: A): String = render(value)
                   |  def twin(value: String): String = render(value)
                   |}""".stripMargin
    assertEquals(found(source), List("twin has the body of general with A fixed to String"))
  }

  test("evidence the twin passes by hand is not the given the general method would find") {
    val source = """object Lints {
                   |  trait Show[A] { def show(value: A): String }
                   |  given Show[String] with { def show(value: String): String = value }
                   |  val loud: Show[String] = new Show[String] { def show(value: String): String = value.toUpperCase }
                   |  def render[A](value: A)(using shown: Show[A]): String = shown.show(value)
                   |  def general[A: Show](value: A): String = render(value)
                   |  def twin(value: String): String = render(value)(using loud)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a given that a macro of the same run expands is found without expanding it") {
    val sources = Seq(
      "Show.scala" ->
        """import scala.quoted.*
          |trait Show[A]
          |object Show {
          |  transparent inline given derived[A]: Show[A] = ${ impl[A] }
          |  def impl[A: Type](using Quotes): Expr[Show[A]] = '{ new Show[A] {} }
          |}""".stripMargin,
      "Lints.scala" ->
        """object Lints {
          |  def render[A](value: A): String = value.toString
          |  def general[A: Show](value: A): String = render(value)
          |  def twin(value: String): String = render(value)
          |  def role(a: Boolean, b: Boolean, name: String): Option[String] =
          |    if (a) Some(name) else if (b) Some(name) else None
          |}""".stripMargin
    )
    val (errors, warnings) =
      Compilations.run(sources.map((name, text) => Compilations.Source(name, text)), Nil)((result, _) =>
        (result.allErrors.map(_.message).toList, result.allWarnings.map(_.message).toList)
      )
    assertEquals(errors, Nil)
    assertEquals(
      Warnings.tagged(warnings, "specialised-twin"),
      List("twin has the body of general with A fixed to String")
    )
    assertEquals(Warnings.tagged(warnings, "identical-branches").size, 1, warnings.mkString("\n"))
  }

  test("a context bound the fixed type cannot satisfy drops the pair") {
    val source = """object Lints {
                   |  trait Show[A]
                   |  final class Hidden
                   |  def render[A](value: A): String = value.toString
                   |  def general[A: Show](value: A): String = render(value)
                   |  def twin(value: Hidden): String = render(value)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("abstract members, differing value parameter counts, trivial bodies, and other owners are left alone") {
    val source = """object Helpers {
                   |  def render[A](value: A): String = value.toString
                   |  def choose[A](left: A, right: A): A = left
                   |}
                   |trait Abstract {
                   |  def general[A](x: A): A
                   |  def twin(x: Int): Int
                   |}
                   |object Counts {
                   |  def general[A](x: A, y: A): A = Helpers.choose(x, y)
                   |  def twin(x: Int): Int = Helpers.choose(x, x)
                   |}
                   |object Literals {
                   |  def general[A](x: A): String = "same"
                   |  def twin(x: String): String = "same"
                   |}
                   |object References {
                   |  def general[A](x: A): A = x
                   |  def twin(x: String): String = x
                   |}
                   |object Equals {
                   |  def first[A](x: A): String = Helpers.render(x)
                   |  def second[B](y: B): String = Helpers.render(y)
                   |}
                   |object Bodies {
                   |  def general[A](x: A): String = Helpers.render(x)
                   |  def twin(x: String): String = Helpers.render(x).trim
                   |}
                   |object First {
                   |  def general[I, O](f: I => O, x: I): O = f(x)
                   |}
                   |object Second {
                   |  def twin[I](f: I => String, x: I): String = f(x)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }
}
