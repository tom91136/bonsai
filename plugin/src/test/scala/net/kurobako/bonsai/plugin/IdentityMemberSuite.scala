package net.kurobako.bonsai.plugin

import munit.FunSuite

class IdentityMemberSuite extends FunSuite {
  private def found(source: String): List[String] =
    Warnings.tagged(Warnings.of(source), "identity-member")

  test("a method that returns its parameter unchanged") {
    val source = """object Lints {
                   |  def same(x: String): String = x
                   |  def wide(x: String): CharSequence = x
                   |}""".stripMargin
    assertEquals(
      found(source),
      List(
        "same returns its parameter x unchanged",
        "wide returns its parameter x unchanged"
      ).sorted
    )
  }

  test("a method that returns its receiver unchanged") {
    val source = """final class Holder {
                   |  def me: Any = this
                   |}""".stripMargin
    assertEquals(found(source), List("me returns its receiver unchanged"))
  }

  test("a member a subclass can override is a default, and one it cannot is reported") {
    val source = """trait Visitor {
                   |  def visit(node: String): String = node
                   |  final def kept(node: String): String = node
                   |}
                   |class Open {
                   |  def hook(value: Int): Int = value
                   |  private def hidden(value: Int): Int = value
                   |  def use: Int = hidden(1)
                   |}""".stripMargin
    assertEquals(
      found(source),
      List("hidden returns its parameter value unchanged", "kept returns its parameter node unchanged")
    )
  }

  test("an extension that reveals an unbounded opaque type is a conversion, a bounded one is not") {
    val source = """object Lints {
                   |  opaque type Under = String
                   |  extension (u: Under) def raw: String = u
                   |  opaque type Bounded <: String = String
                   |  extension (b: Bounded) def bounded: String = b
                   |  extension (s: String) def itself: String = s
                   |  opaque type Wrapped = Int
                   |  def wrap(value: Int): Wrapped = value
                   |  extension (w: Wrapped) def again: Wrapped = w
                   |}""".stripMargin
    assertEquals(
      found(source),
      List(
        "again returns its receiver unchanged",
        "bounded returns its receiver unchanged",
        "itself returns its receiver unchanged"
      ).sorted
    )
  }

  test("overrides, given instances, anonymous classes, using clauses, inline and this.type members are left alone") {
    val source = """trait Base { def kept(x: String): String }
                   |class Impl extends Base {
                   |  override def kept(x: String): String = x
                   |  def widened(x: Int): Long = x
                   |  def worked(x: String): String = x.trim
                   |  def contextual(x: String)(using Ordering[String]): String = x
                   |  inline def inlined(x: String): String = x
                   |  def self: this.type = this
                   |}
                   |trait Marker
                   |object Lints {
                   |  given Marker with {
                   |    def same(x: String): String = x
                   |  }
                   |  val anonymous: AnyRef = new AnyRef {
                   |    def same(x: String): String = x
                   |  }
                   |}
                   |class Defaulted(text: String) {
                   |  def show(render: => String = text): String = render + "!"
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }
}
