// format: off
package fix

object UnrenderedDocComment {

  /** documents Value */
  private val Value = 1

  /** documents Method */
  private def method(value: Int): Int = value

  /** documents PrivateClass */
  private class PrivateClass

  /** documents PrivateObject */
  private object PrivateObject

  /** documents Alias */
  private type Alias = Int

  /** documents Qualified */
  private[fix] val Qualified = 2

  /** documents Annotated */
  @deprecated("x", "1")
  private val Annotated = 3

  /** documents Noted */
  // a plain note
  private val Noted = 4

  trait Declared {
    /** documents AbstractAlias */
    private type AbstractAlias = Int
  }

  object Nested {
    /** documents NestedValue */
    private val NestedValue = 5
  }

  val anonymous: AnyRef = new AnyRef {
    /** documents AnonymousMember */
    private val AnonymousMember = 6
  }

  def scope(): Int = {
    /** documents a local value */
    val local = 1

    /** documents a local def */
    def twice(value: Int): Int = value * 2

    /** documents a local class */
    class Local(val value: Int)

    /** documents a local given */
    given sampled: Int = local

    /** documents a local noted value */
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

  /** documents AfterBlock */
  private def afterBlock: Int = 14
}
