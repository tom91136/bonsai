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
}
