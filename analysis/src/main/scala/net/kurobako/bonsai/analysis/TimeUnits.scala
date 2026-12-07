package net.kurobako.bonsai.analysis

/** Bare `Long` fields of one package that the build fills from different time units, so that a reader cannot tell
  * microseconds from milliseconds without finding the code that writes the field.
  */
object TimeUnits {

  /** A `Long` field of a case class, with the one time unit its constructions give it. */
  case class Store(
      product: String,
      node: String,
      packageName: String,
      field: String,
      unit: String,
      suppressed: Set[String]
  )

  object Model {
    val empty: Model = Model(Vector.empty)
  }

  case class Model(stores: Vector[Store]) {
    def joined(other: Model): Model = Model(stores ++ other.stores)
  }

  private val Remedy = "keep one unit, or store an Instant or a FiniteDuration"

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] = {
    val fields = model.stores.groupBy(store => (store.product, store.field)).values.flatMap { stores =>
      Option.when(stores.map(_.unit).distinct.sizeIs == 1)(stores.head)
    }
    fields.groupBy(_.packageName).toVector.sortBy(_._1).flatMap { (_, stored) =>
      stored.toVector.sortBy(store => (store.product, store.field)).flatMap { store =>
        val others = stored.filter(_.unit != store.unit).toVector.sortBy(other => (other.product, other.field))
        val keeps  = others.groupBy(_.unit).toVector.sortBy(_._1).map { (unit, group) =>
          s"${group.map(other => s"${Finding.simple(other.product)}.${other.field}").mkString(", ")} in $unit"
        }
        Option.when(others.nonEmpty)(
          s"${Finding.simple(store.product)}.${store.field} is a Long of ${store.unit}, but the same package keeps " +
            s"${keeps.mkString(" and ")}; $Remedy"
        ).flatMap(Finding.at(nodes, store.node, Finding.Rule.MixedTimeUnits, _, suppressed = store.suppressed))
      }
    }
  }
}
