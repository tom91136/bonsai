/*
rule = AnonymousGiven
 */
package fix

import scala.annotation.unused
import scala.quoted.*

object AnonymousGiven {
  case class Celsius(value: Int)
  case class Kelvin(value: Int)
  case class Fahrenheit(value: Int)
  case class Rank(value: Int)
  case class Rankine(value: Int)

  private given ascending: Ordering[Celsius] = Ordering.by(_.value) // assert: AnonymousGiven.anonymous-given
  private given descending: Ordering[Kelvin] = Ordering.by(-_.value)
  given exported: Ordering[Fahrenheit]       = Ordering.by(-_.value)
  private[fix] given qualified: Ordering[Rankine] = Ordering.by(_.value)

  private given ranked: Ordering[Rank] with { // assert: AnonymousGiven.anonymous-given
    def compare(left: Rank, right: Rank): Int = left.value - right.value
  }

  def sorted(values: List[Celsius]): List[Celsius] = values.sorted
  def kelvins(values: List[Kelvin]): List[Kelvin]  = values.sortWith(descending.lt)

  def max(xs: List[Celsius])(using order: Ordering[Celsius]) = xs.max // assert: AnonymousGiven.anonymous-using
  def constrained(values: List[Celsius])(using order: Ordering[Celsius]): Celsius = values.head // assert: AnonymousGiven.anonymous-using
  def annotated(values: List[Celsius])(using @unused order: Ordering[Celsius]): Celsius = values.head
  def smallest(values: List[Celsius])(using order: Ordering[Celsius]): Celsius = values.minBy(identity)(using order)
  def anonymous(values: List[Celsius])(using Ordering[Celsius]): Celsius       = values.max
  def mixed(values: List[Celsius])(using order: Ordering[Celsius], numeric: Numeric[Int]): Celsius = /* assert: AnonymousGiven.anonymous-using
                                                                   ^^^^^^^
numeric is never referenced by name; give it a clause of its own, `(using Numeric[Int])`
*/
    values.min(using order)

  def local(values: List[Kelvin]): Kelvin = {
    given byValue: Ordering[Kelvin] = Ordering.by(_.value) // assert: AnonymousGiven.anonymous-given
    values.max
  }

  def clashing(values: List[Kelvin]): Kelvin = {
    given first: Ordering[Kelvin]  = Ordering.by(_.value)
    given second: Ordering[Kelvin] = Ordering.by(-_.value)
    values.max(using first)
  }

  def clashingBodies(values: List[Rank]): Rank = {
    given firstBody: Ordering[Rank] with {
      def compare(left: Rank, right: Rank): Int = left.value - right.value
    }
    given secondBody: Ordering[Rank] with {
      def compare(left: Rank, right: Rank): Int = right.value - left.value
    }
    values.min(using firstBody)
  }

  trait Sorter { def sort(values: List[Celsius])(using order: Ordering[Celsius]): List[Celsius] }

  class Ranking(using order: Ordering[Celsius]) { // assert: AnonymousGiven.anonymous-using
    def rank(values: List[Celsius]): List[Celsius] = values.sorted
  }
  class Explicit(using order: Ordering[Celsius]) {
    def rank(values: List[Celsius]): List[Celsius] = values.sorted(using order)
  }
  class Field(using val order: Ordering[Celsius])

  object Macros {
    def describeImpl[A: Type](base: Expr[Ordering[A]])(using Quotes): Expr[String] = Expr("ordering")
    inline def describe[A](using base: Ordering[A]): String                        = ${ describeImpl[A]('base) }
  }
}
