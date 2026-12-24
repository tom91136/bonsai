/*
rule = BannedSyntax
 */
package fix

class Courier(val id: Int)
object Courier {
  val First: Int = 1
}

class Pallet(val bays: Int, val held: Set[Int])
object Pallet {
  def apply(bays: Int): Pallet = new Pallet(bays, Set.empty)
}

trait Stacks {
  def apply(size: Int): String = size.toString
}
class Crate(val bays: Int, val held: Set[Int])
object Crate extends Stacks

class Parcel(val id: Int)
object Parcel {
  val First: Int = 1
}

case class Voucher(id: Int)
