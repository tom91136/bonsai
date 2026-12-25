package net.kurobako.bonsai.plugin

import munit.FunSuite

class TuplesSuite extends FunSuite {

  test("a written tuple whose element type repeats three times is uniform, adjacent or not") {
    val source = """object Lints {
      |  def names(parts: (String, String, String)): Unit = ()
      |  def spread(parts: (String, Int, String, Boolean, String)): Unit = ()
      |  def pair(parts: (String, String)): Unit = ()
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
      |  def names(parts: (first: String, second: String, third: String)): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a nested tuple is reported at the inner tuple when that one is uniform by itself") {
    val source = """object Lints {
      |  def nest(parts: ((String, String, String), Int, Long)): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("an override is silent and the overridden declaration is reported once") {
    val source = """trait Source {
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
      |  def same(parts: (Name, Name, Name)): Unit = ()
      |  def pick(parts: (Name, String, String)): Unit = ()
      |}""".stripMargin
    val found = Warnings.tagged(Warnings.of(source), "uniform-tuple")
    assertEquals(found.size, 1, found.mkString("\n"))
  }

  test("an opaque type inside a type argument is its own type") {
    val source = """object Lints {
      |  opaque type Name = String
      |  def mixed(parts: (List[Name], List[String], List[String])): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("an alias to an opaque type inside a type argument is its own type") {
    val source = """object Lints {
      |  opaque type Name = String
      |  type Alias = Name
      |  def mixed(parts: (List[Alias], List[String], List[String])): Unit = ()
      |}""".stripMargin
    assertEquals(Warnings.tagged(Warnings.of(source), "uniform-tuple"), Nil)
  }

  test("a type alias inside a type argument is dealiased") {
    val source = """object Lints {
      |  type Text = String
      |  def mixed(parts: (List[Text], List[String], List[String])): Unit = ()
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
      |  def names(parts: (String, String, String)): Unit = ()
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
      |  def names(parts: (String, String, String)): Unit = ()
      |}""".stripMargin
    val found = Warnings.of(source).filter(_.contains("[bonsai:uniform-tuple]"))
    assertEquals(found.size, 3, found.mkString("\n"))
    assertEquals(found.count(_.contains("use a case class")), 3, found.mkString("\n"))
  }
}
