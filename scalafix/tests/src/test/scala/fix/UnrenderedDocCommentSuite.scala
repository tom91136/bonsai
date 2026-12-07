package fix

import net.kurobako.bonsai.scalafix.UnrenderedDocComment as Rule
import org.scalatest.funsuite.AnyFunSuite
import scala.meta.Input
import scalafix.internal.config.ScalaVersion
import scalafix.internal.v1.Rules
import scalafix.v1.SyntacticDocument

/** Covers doc comments that a single-line fixture cannot assert, such as one spanning several lines. */
class UnrenderedDocCommentSuite extends AnyFunSuite {
  private def reported(source: String): List[Int] = {
    val document =
      SyntacticDocument.fromInput(Input.VirtualFile("UnrenderedDocCommentSuite.scala", source), ScalaVersion.scala3)
    Rules(List(Rule())).syntacticPatch(document, suppress = false).diagnostics
      .map(_.position.startLine + 1)
      .sorted
  }

  test("a multi-line doc comment on a private declaration reports on its first line") {
    val source =
      """object Doc {
        |  /** describes Readers
        |    * across several lines
        |    */
        |  private val Readers = 4
        |}""".stripMargin
    assert(reported(source) == List(2))
  }

  test("a doc comment on a local definition reports") {
    val source =
      """object Doc {
        |  def run(): Int =
        |    /** describes the local */
        |    val local = 1
        |    local
        |}""".stripMargin
    assert(reported(source) == List(3))
  }

  test("a doc comment on a private abstract declaration reports") {
    val source =
      """trait Doc {
        |  /** describes hidden */
        |  private def hidden: Int
        |}""".stripMargin
    assert(reported(source) == List(2))
  }

  test("a doc comment on an extension method stays silent") {
    val source =
      """object Doc {
        |  extension (value: Int) {
        |    /** describes twice */
        |    def twice: Int = value * 2
        |  }
        |}""".stripMargin
    assert(reported(source).isEmpty)
  }

  test("a doc comment on a top-level private definition reports") {
    val source =
      """/** describes hidden */
        |private def hidden: Int = 1""".stripMargin
    assert(reported(source) == List(1))
  }

  test("a multi-line doc comment on a public declaration stays silent") {
    val source =
      """object Doc {
        |  /** describes Readers
        |    * across several lines
        |    */
        |  val Readers = 4
        |}""".stripMargin
    assert(reported(source).isEmpty)
  }
}
