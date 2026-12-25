package net.kurobako.bonsai.plugin

import munit.FunSuite

class TuplesSuite extends FunSuite {

  test("a written tuple whose element type repeats three times is uniform, adjacent or not") {
    val source = """object Lints {
      |  private def names(parts: (String, String, String)): Unit = ()
      |  private def spread(parts: (String, Int, String, Boolean, String)): Unit = ()
      |  private def pair(parts: (String, String)): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 2, found.mkString("\n"))
  }

  test("a tuple built or taken apart without a written type is silent") {
    val source = """object Lints {
      |  def build(a: String): Unit = {
      |    val parts = (a, a, a)
      |    val (x, y, z) = parts
      |    val pairs = for ((p, q, r) <- List((a, a, a))) yield (p, q, r)
      |    val zipped = List(1, 2, 3).zip(List(4, 5, 6)).map { case (u, v) => (u, v, u) }
      |    ()
      |  }
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a tuple inside a type-level computation is silent") {
    val source = """object Lints {
      |  type Mapped = Tuple.Map[(Int, Int, Int), Option]
      |  type Cons = String *: Int *: Int *: EmptyTuple
      |  type Pick[X] = X match { case (a, b, c) => a }
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a named tuple is silent") {
    assume(Compilations.minor >= 7, "named tuples need Scala 3.7")
    val source = """object Lints {
      |  private def names(parts: (first: String, second: String, third: String)): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a nested tuple is reported at the inner tuple when that one is uniform by itself") {
    val source = """object Lints {
      |  private def nest(parts: ((String, String, String), Int, Long)): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("an override is silent and the overridden declaration is reported once") {
    val source = """private trait Source {
      |  def load(key: String): (String, String, String)
      |}
      |object Lints extends Source {
      |  def load(key: String): (String, String, String) = (key, key, key)
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("an opaque type repeated three times is uniform, and a single opaque element is not a repeat") {
    val source = """object Lints {
      |  opaque type Name = String
      |  private def same(parts: (Name, Name, Name)): Unit = ()
      |  private def pick(parts: (Name, String, String)): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("an opaque type inside a type argument is its own type") {
    val source = """object Lints {
      |  opaque type Name = String
      |  private def mixed(parts: (List[Name], List[String], List[String])): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("an alias to an opaque type inside a type argument is its own type") {
    val source = """object Lints {
      |  opaque type Name = String
      |  type Alias = Name
      |  private def mixed(parts: (List[Alias], List[String], List[String])): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a type alias inside a type argument is dealiased") {
    val source = """object Lints {
      |  type Text = String
      |  private def mixed(parts: (List[Text], List[String], List[String])): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("a constructor parameter is a written parameter") {
    val source = """object Lints {
      |  class Holder(parts: (String, String, String))
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("a local or private tuple is suggested as a named tuple from Scala 3.7, and a public one as a case class") {
    assume(Compilations.minor >= 7, "named tuples need Scala 3.7")
    val source = """object Lints {
      |  def run(): Unit = {
      |    val parts: (String, String, String) = ("a", "b", "c")
      |    ()
      |  }
      |  private def hidden(parts: (String, String, String)): Unit = ()
      |  val names: (String, String, String) = ("a", "b", "c")
      |}""".stripMargin
    val found = Warnings.of(source).filter(_.contains("[bonsai:uniform-tuple]"))
    assertEquals(found.size, 3, found.mkString("\n"))
    assertEquals(found.count(_.contains("use a named tuple")), 2, found.mkString("\n"))
    assertEquals(found.count(_.contains("use a case class")), 1, found.mkString("\n"))
  }

  test("a local or private tuple is suggested as a case class before Scala 3.7") {
    assume(Compilations.minor < 7, "checks the case class fallback")
    val source = """object Lints {
      |  def run(): Unit = {
      |    val parts: (String, String, String) = ("a", "b", "c")
      |    ()
      |  }
      |  private def hidden(parts: (String, String, String)): Unit = ()
      |  val names: (String, String, String) = ("a", "b", "c")
      |}""".stripMargin
    val found = Warnings.of(source).filter(_.contains("[bonsai:uniform-tuple]"))
    assertEquals(found.size, 3, found.mkString("\n"))
    assertEquals(found.count(_.contains("use a case class")), 3, found.mkString("\n"))
  }

  test("a public method's parameters and result are not reported, and a private method's are") {
    val source = """object Lints {
      |  def names(parts: (String, String, String)): (String, String, String) = parts
      |  private def hidden(parts: (String, String, String)): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(3))
  }

  test("a public val is reported") {
    val source = """class Holder {
      |  val names: (String, String, String) = ("a", "b", "c")
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a type alias is reported") {
    val source = """object Lints {
      |  type Names = (String, String, String)
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a tuple type inside a body is reported") {
    val source = """object Lints {
      |  def run(): Unit = {
      |    val parts: List[(String, String, String)] = Nil
      |    ()
      |  }
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(3))
  }

  test("a class constructor parameter is reported once") {
    val source = """object Lints {
      |  class Holder(val parts: (String, String, String))
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a public case class constructor's parameters are not reported") {
    val source = """object Lints {
      |  case class Holder(parts: (String, String, String))
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), Nil)
  }

  test("a private case class constructor's parameters are reported once") {
    val source = """object Lints {
      |  private case class Holder(parts: (String, String, String))
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a case class with a private constructor is reported once") {
    val source = """object Lints {
      |  case class Holder private (parts: (String, String, String))
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a case class inside a private object is reported once") {
    val source = """object Lints {
      |  private object Inner {
      |    case class Holder(parts: (String, String, String))
      |  }
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(3))
  }

  test("a using clause parameter of a public method is reported") {
    val source = """object Lints {
      |  def names(using parts: (String, String, String)): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a type parameter bound of a public method is reported") {
    val source = """object Lints {
      |  def names[T <: (String, String, String)](parts: T): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(2))
  }

  test("a protected method's parameters and result are reported") {
    val source = """object Lints {
      |  class Base {
      |    protected def names(parts: (String, String, String)): (String, String, String) = parts
      |  }
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(3, 3))
  }

  test("a top-level private method's parameters are reported") {
    val source = """private def names(parts: (String, String, String)): Unit = ()"""
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(1))
  }

  test("a method inside a private object is reported") {
    val source = """object Lints {
      |  private object Inner {
      |    def names(parts: (String, String, String)): Unit = ()
      |  }
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), List(3))
  }

  test("a tuple inside a Map in a public method signature is not reported") {
    val source = """object Lints {
      |  def names(parts: Map[String, (String, String, String)]): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), Nil)
  }

  test("a tuple inside a function type in a public method signature is not reported") {
    val source = """object Lints {
      |  def names(parts: ((String, String, String)) => Unit): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.lines(source, "uniform-tuple"), Nil)
  }
}
