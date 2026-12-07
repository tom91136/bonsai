package fix

import net.kurobako.bonsai.scalafix.UnrenderedDocComment as Rule
import org.scalatest.funsuite.AnyFunSuite
import scala.meta.Input
import scalafix.internal.config.ScalaVersion
import scalafix.internal.v1.Rules
import scalafix.v1.SyntacticDocument

/** Covers doc comments that a single-line fixture cannot assert, such as one spanning several lines. */
class UnrenderedDocCommentSuite extends AnyFunSuite {
  private def run(source: String): (List[Int], String) = {
    val document =
      SyntacticDocument.fromInput(Input.VirtualFile("UnrenderedDocCommentSuite.scala", source), ScalaVersion.scala3)
    val result = Rules(List(Rule())).syntacticPatch(document, suppress = false)
    (result.diagnostics.map(_.position.startLine + 1).sorted, result.fixed)
  }

  private def reported(source: String): List[Int] = run(source)._1

  private def fixed(source: String): String = run(source)._2

  test("a multi-line doc comment on a private declaration becomes line comments") {
    val source =
      """object Doc {
        |  /** describes Readers
        |    * across several lines
        |    */
        |  private val Readers = 4
        |}""".stripMargin
    assert(reported(source) == List(5))
    assert(
      fixed(source) ==
        """object Doc {
          |  // describes Readers
          |  // across several lines
          |  private val Readers = 4
          |}""".stripMargin
    )
  }

  test("a doc comment on a local definition reports on the definition") {
    val source =
      """object Doc {
        |  def run(): Int =
        |    /** describes the local */
        |    val local = 1
        |    local
        |}""".stripMargin
    assert(reported(source) == List(4))
    assert(
      fixed(source) ==
        """object Doc {
          |  def run(): Int =
          |    // describes the local
          |    val local = 1
          |    local
          |}""".stripMargin
    )
  }

  test("a doc comment on a private abstract declaration reports on the declaration") {
    val source =
      """trait Doc {
        |  /** describes hidden */
        |  private def hidden: Int
        |}""".stripMargin
    assert(reported(source) == List(3))
    assert(
      fixed(source) ==
        """trait Doc {
          |  // describes hidden
          |  private def hidden: Int
          |}""".stripMargin
    )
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
    assert(fixed(source) == source)
  }

  test("a doc comment on a top-level private definition becomes a line comment") {
    val source =
      """/** describes hidden */
        |private def hidden: Int = 1""".stripMargin
    assert(reported(source) == List(2))
    assert(
      fixed(source) ==
        """// describes hidden
          |private def hidden: Int = 1""".stripMargin
    )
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
    assert(fixed(source) == source)
  }

  test("a one-line doc comment becomes one line comment") {
    val source =
      """object Doc {
        |  /** describes Value */
        |  private val Value = 1
        |}""".stripMargin
    assert(
      fixed(source) ==
        """object Doc {
          |  // describes Value
          |  private val Value = 1
          |}""".stripMargin
    )
  }

  test("a blank line inside a doc comment becomes a bare line comment") {
    val source =
      """object Doc {
        |  /**
        |    * describes Value
        |    *
        |    * after a blank line
        |    */
        |  private val Value = 1
        |}""".stripMargin
    assert(reported(source) == List(7))
    assert(
      fixed(source) ==
        """object Doc {
          |  // describes Value
          |  //
          |  // after a blank line
          |  private val Value = 1
          |}""".stripMargin
    )
  }

  test("a doc comment at a local indentation keeps the declaration's indentation") {
    val source =
      """object Doc {
        |  def run(): Int = {
        |    /** describes a local value
        |      * over several lines
        |      */
        |    val local = 1
        |    local
        |  }
        |}""".stripMargin
    assert(reported(source) == List(6))
    assert(
      fixed(source) ==
        """object Doc {
          |  def run(): Int = {
          |    // describes a local value
          |    // over several lines
          |    val local = 1
          |    local
          |  }
          |}""".stripMargin
    )
  }

  test("a doc comment on the declaration's own line moves the declaration to the next line") {
    val source =
      """object Doc {
        |  /** describes Value */ private val Value = 1
        |}""".stripMargin
    assert(reported(source) == List(2))
    assert(
      fixed(source) ==
        """object Doc {
          |  // describes Value
          |  private val Value = 1
          |}""".stripMargin
    )
  }

  test("a doc comment sharing its line with code before it keeps the doc comment") {
    val source =
      """object Doc {
        |  val before = 1; /** describes Hidden */
        |  private val Hidden = 2
        |}""".stripMargin
    assert(reported(source) == List(3))
    assert(fixed(source) == source)
  }

  test("a rewritten doc comment is stable") {
    val source =
      """object Doc {
        |  /** describes Readers
        |    *
        |    * across several lines
        |    */
        |  private val Readers = 4
        |}""".stripMargin
    val once = fixed(source)
    assert(once != source)
    assert(reported(once).isEmpty)
    assert(fixed(once) == once)
  }
}
