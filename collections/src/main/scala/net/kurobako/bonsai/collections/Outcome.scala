package net.kurobako.bonsai.collections

object Outcome {

  /** What a law says of its steps in Java: the `message`, and the `render` of the expression that replaces them from
    * the text of their receiver, when the law has an exact rewrite in Java.
    */
  case class Java(message: String, render: Option[String => String])
}

/** What a law found for the steps from `from` until `until`, by the law's `id`. The compiler plugin reports what is
  * `lint`, and the whole-build analysis what is `analysis`; the javac plugin reports what has a `java` form.
  */
enum Outcome {
  def law: String
  def from: Int
  def until: Int
  def message: String
  def analysis: Boolean
  def java: Option[Outcome.Java]

  def lint: Boolean = true

  /** An exact replacement: `render` gives the expression that replaces the steps, from the text of their receiver. */
  case Rewrite(
      law: String,
      from: Int,
      until: Int,
      message: String,
      render: String => String,
      analysis: Boolean = false,
      java: Option[Outcome.Java] = None
  )

  /** An improvement whose conditions do not all hold, or that changes how the code evaluates, so it is reported. A
    * report that is `viewable` finds steps a view runs in one pass, and is `pure` when none of their functions has an
    * effect that running the steps in turn on each element would reorder.
    */
  case Report(
      law: String,
      from: Int,
      until: Int,
      message: String,
      override val lint: Boolean = true,
      analysis: Boolean = false,
      viewable: Boolean = false,
      pure: Boolean = false,
      java: Option[Outcome.Java] = None
  )
}
