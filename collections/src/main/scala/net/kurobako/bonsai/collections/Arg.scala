package net.kurobako.bonsai.collections

object Arg {

  /** A function that tests its parameter for equality with a value (`equal`) or for inequality, where `constant` is the
    * source of a value that is the same on every call, cannot throw and does not mention the parameter, and
    * `assignable` when its type conforms to the parameter's, so a method that takes the element accepts it.
    */
  case class Comparison(equal: Boolean, constant: String, assignable: Boolean = true)
}

/** An argument of a step, or the receiver of a chain, with what its front end knows of it. `pure` holds when calling it
  * has no effect a rewrite could reorder, repeat or drop; front ends say so only when they know.
  */
trait Arg {
  def text: String
  def pure: Boolean
  def identity: Boolean = false

  /** The number of the tuple component the function selects, so `_._1` is `Some(1)`. */
  def projection: Option[Int] = None
  def literal: Option[Any]    = None

  /** The equality test against a constant the function is, if it is one. */
  def comparison: Option[Arg.Comparison] = None

  /** The source of the set whose `contains` the function is, if it is one. */
  def membership: Option[String] = None

  /** The shape of the argument the function takes apart: the pattern it matches, the tuple it reads components of, or
    * the type it tests, written as a pattern with every name replaced by `_`.
    */
  def inspects: Option[String] = None

  /** The shape of the argument the function binds apart: the pattern it matches, or the type it casts to. */
  def destructures: Option[String] = None

  /** Whether the function only selects a member of its argument, such as `_.name` or `x => x.name`. */
  def selection: Boolean = false

  /** Whether the argument has the type `Nothing`, so that it never gives a value. */
  def diverges: Boolean = false

  /** The qualified name of the type the argument has, with its type arguments, when the front end knows it. */
  def valueType: Option[String] = None

  /** The type the function gives, named as `valueType` names a type. */
  def resultType: Option[String] = None

  /** The call of this function on `value`, written as source. */
  def applied(value: String): String
}
