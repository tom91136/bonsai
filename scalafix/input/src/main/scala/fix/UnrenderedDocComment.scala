/*
rule = UnrenderedDocComment
 */
// format: off
package fix

object UnrenderedDocComment {

  /** documents Value */
  private val Value = 1// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents Method */
  private def method(value: Int): Int = value// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents PrivateClass */
  private class PrivateClass// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents PrivateObject */
  private object PrivateObject// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents Alias */
  private type Alias = Int// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents Qualified */
  private[fix] val Qualified = 2// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents Annotated */
  @deprecated("x", "1")// assert: UnrenderedDocComment.unrendered-doc-comment
  private val Annotated = 3

  /** documents Noted */
  // a plain note
  private val Noted = 4// assert: UnrenderedDocComment.unrendered-doc-comment

  trait Declared {
    /** documents AbstractAlias */
    private type AbstractAlias = Int// assert: UnrenderedDocComment.unrendered-doc-comment
  }

  object Nested {
    /** documents NestedValue */
    private val NestedValue = 5// assert: UnrenderedDocComment.unrendered-doc-comment
  }

  val anonymous: AnyRef = new AnyRef {
    /** documents AnonymousMember */
    private val AnonymousMember = 6// assert: UnrenderedDocComment.unrendered-doc-comment
  }

  def scope(): Int = {
    /** documents a local value */
    val local = 1// assert: UnrenderedDocComment.unrendered-doc-comment

    /** documents a local def */
    def twice(value: Int): Int = value * 2// assert: UnrenderedDocComment.unrendered-doc-comment

    /** documents a local class */
    class Local(val value: Int)// assert: UnrenderedDocComment.unrendered-doc-comment

    /** documents a local given */
    given sampled: Int = local// assert: UnrenderedDocComment.unrendered-doc-comment

    /** documents a local noted value */
    // a plain note
    val noted = 2// assert: UnrenderedDocComment.unrendered-doc-comment

    twice(local) + sampled + new Local(noted).value
  }

  /** documents Public */
  val Public = 7

  /** documents Protected */
  protected val Protected = 8

  /** documents PublicMethod */
  def publicMethod: Int = Public

  /* a plain comment */
  private val Plain = 9

  // a line comment
  private val Line = 10

  /**/
  private val Empty = 11

  /** documents a member
    * over several lines
    */
  val Multi = 12

  /** documents Parameter */
  class Parameter(/** documents the field */ private val field: Int)

  def tail(): Int = {
    val value = 13
    value
    /** documents nothing */
  }

  /** documents AfterBlock */
  private def afterBlock: Int = 14// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents OneLine */
  private val OneLine = 15// assert: UnrenderedDocComment.unrendered-doc-comment

  /**
    * documents a multi-line comment
    * over several lines
    */
  private val MultiLine = 16// assert: UnrenderedDocComment.unrendered-doc-comment

  /** documents Blank
    *
    * after a blank line
    */
  private val Blank = 17// assert: UnrenderedDocComment.unrendered-doc-comment

  def nested(): Int = {
    /**
      * documents an indented local
      */
    def local(): Int = 1// assert: UnrenderedDocComment.unrendered-doc-comment

    local()
  }

  /** documents Inline */ private val Inline = 18// assert: UnrenderedDocComment.unrendered-doc-comment

  val before = 19; /** documents Unconvertible */
  private val Unconvertible = 20// assert: UnrenderedDocComment.unrendered-doc-comment
}
