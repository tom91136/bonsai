// format: off
package fix

object EmptyCollectionSelf {
  case class Value(items: Set[Int] = Set.empty)
  object Value {
    val before: Value = Value()
    val empty: Value = Value()
    def later: Value = Value.empty
  }

  case class Total(items: Set[Int] = Set.empty)
  object Total {
    def empty: Total = Total()
  }

  object Other {
    val empty: Value = Value.empty
    val value: Value = Value.empty
  }
}
