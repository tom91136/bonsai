/*
rule = UnrenderedDocComment
 */
// format: off
package fix

object UnrenderedDocComment {

  /** documents Value */// assert: UnrenderedDocComment.unrendered-doc-comment
  private val Value = 1

  /** documents Method */// assert: UnrenderedDocComment.unrendered-doc-comment
  private def method(value: Int): Int = value

  /** documents PrivateClass */// assert: UnrenderedDocComment.unrendered-doc-comment
  private class PrivateClass

  /** documents PrivateObject */// assert: UnrenderedDocComment.unrendered-doc-comment
  private object PrivateObject

  /** documents Alias */// assert: UnrenderedDocComment.unrendered-doc-comment
  private type Alias = Int

  /** documents Qualified */// assert: UnrenderedDocComment.unrendered-doc-comment
  private[fix] val Qualified = 2

  /** documents Annotated */// assert: UnrenderedDocComment.unrendered-doc-comment
  @deprecated("x", "1")
  private val Annotated = 3

  /** documents Noted */// assert: UnrenderedDocComment.unrendered-doc-comment
  // a plain note
  private val Noted = 4

  trait Declared {
    /** documents AbstractAlias */// assert: UnrenderedDocComment.unrendered-doc-comment
    private type AbstractAlias = Int
  }

  object Nested {
    /** documents NestedValue */// assert: UnrenderedDocComment.unrendered-doc-comment
    private val NestedValue = 5
  }

  val anonymous: AnyRef = new AnyRef {
    /** documents AnonymousMember */// assert: UnrenderedDocComment.unrendered-doc-comment
    private val AnonymousMember = 6
  }

  def scope(): Int = {
    /** documents a local value */// assert: UnrenderedDocComment.unrendered-doc-comment
    val local = 1

    /** documents a local def */// assert: UnrenderedDocComment.unrendered-doc-comment
    def twice(value: Int): Int = value * 2

    /** documents a local class */// assert: UnrenderedDocComment.unrendered-doc-comment
    class Local(val value: Int)

    /** documents a local given */// assert: UnrenderedDocComment.unrendered-doc-comment
    given sampled: Int = local

    /** documents a local noted value */// assert: UnrenderedDocComment.unrendered-doc-comment
    // a plain note
    val noted = 2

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

  /** documents AfterBlock */// assert: UnrenderedDocComment.unrendered-doc-comment
  private def afterBlock: Int = 14
}
