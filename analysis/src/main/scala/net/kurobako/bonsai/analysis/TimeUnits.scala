package net.kurobako.bonsai.analysis

/** Bare `Long` counts of time that the build fills from one unit and reads as another: fields of one package that hold
  * different units, so that a reader cannot tell microseconds from milliseconds without finding the code that writes
  * the field, and parameters that a call gives a unit other than the one their method reads.
  */
object TimeUnits {

  /** A `Long` field of a case class, with the one time unit a construction gives it, or `None` where the construction
    * rescales that unit's count.
    */
  case class Store(
      product: String,
      node: String,
      packageName: String,
      field: String,
      unit: Option[String],
      suppressed: Set[String]
  )

  case class Parameter(slot: Dictionaries.Slot, node: String, name: String, returned: Boolean)

  enum Reading {
    case Converts(slot: Dictionaries.Slot, unit: String)
    case Stores(slot: Dictionaries.Slot, product: String, field: String)
    case Forwards(slot: Dictionaries.Slot, into: Dictionaries.Slot)
    case Chooses(slot: Dictionaries.Slot)
  }

  case class Pass(
      into: Dictionaries.Slot,
      count: Either[Dictionaries.Slot, String],
      caller: String,
      node: String,
      line: Int
  )

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty, Vector.empty, Vector.empty)
  }

  case class Model(
      stores: Vector[Store],
      parameters: Vector[Parameter],
      readings: Vector[Reading],
      passes: Vector[Pass]
  ) {
    def joined(other: Model): Model =
      Model(stores ++ other.stores, parameters ++ other.parameters, readings ++ other.readings, passes ++ other.passes)
  }

  // a field that names its unit, or an epoch, is meant to be read as one
  private val Named = Set(
    "nanos",
    "micros",
    "millis",
    "ms",
    "secs",
    "seconds",
    "minutes",
    "hours",
    "days",
    "nano",
    "micro",
    "milli",
    "second",
    "epoch"
  )

  private val Kept   = "keep one unit, or store an Instant or a FiniteDuration"
  private val Passed = "keep one unit, or pass an Instant or a FiniteDuration"

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    fields(model.stores.filterNot(store => declared(store.field)), nodes) ++ parameters(model, nodes)

  private def declared(field: String): Boolean =
    field.split("(?<=[a-z0-9])(?=[A-Z])|_").exists(word => Named(word.toLowerCase))

  // the fields that every construction with a unit gives the same one
  private def known(stores: Vector[Store]): Map[(String, String), (Store, String)] =
    stores.groupBy(store => (store.product, store.field)).flatMap { (field, stores) =>
      stores.map(_.unit).distinct match {
        case Vector(Some(unit)) => Some(field -> (stores.head, unit))
        case _                  => None
      }
    }

  private def fields(stores: Vector[Store], nodes: Map[String, Node]): Vector[Finding] =
    known(stores).values.groupBy((store, _) => store.packageName).toVector.sortBy(_._1).flatMap { (_, stored) =>
      stored.toVector.sortBy((store, _) => (store.product, store.field)).flatMap { (store, unit) =>
        val others =
          stored.filter((_, found) => found != unit).toVector.sortBy((other, _) => (other.product, other.field))
        val keeps = others.groupMap(_._2)(_._1).toVector.sortBy(_._1).map { (found, group) =>
          s"${group.map(other => s"${Finding.simple(other.product)}.${other.field}").mkString(", ")} in $found"
        }
        Option.when(others.nonEmpty)(
          s"${Finding.simple(store.product)}.${store.field} is a Long of $unit, but the same package keeps " +
            s"${keeps.mkString(" and ")}; $Kept"
        ).flatMap(Finding.at(nodes, store.node, Finding.Rule.MixedTimeUnits, _, suppressed = store.suppressed))
      }
    }

  private def parameters(model: Model, nodes: Map[String, Node]): Vector[Finding] = {
    val held   = known(model.stores).view.mapValues(_._2).toMap
    val direct = model.readings.flatMap {
      case Reading.Converts(slot, unit)                => Some(slot -> unit)
      case Reading.Stores(slot, product, field)        => held.get(product -> field).map(slot -> _)
      case Reading.Forwards(_, _) | Reading.Chooses(_) => None
    }.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
    val forwards = model.readings.collect { case Reading.Forwards(slot, into) => slot -> into }.groupMap(_._1)(_._2)
    val choosing = model.readings.collect { case Reading.Chooses(slot) => slot }.toSet

    // The units the body reads `slot` in, where `None` stands for a unit it chooses as it runs.
    def read(slot: Dictionaries.Slot): Set[Option[String]] =
      Reachable.from(Vector(slot))(at =>
        if (choosing(at) || direct.contains(at)) Vector.empty else forwards.getOrElse(at, Vector.empty)
      ).flatMap(at => if (choosing(at)) Set(None) else direct.getOrElse(at, Set.empty).map(Some(_)))

    val defined = model.parameters.map(parameter => parameter.slot -> parameter).toMap
    val passed  = model.passes.distinct.flatMap { pass =>
      pass.count.fold(from => direct.get(from).filter(_.sizeIs == 1).map(_.head), Some(_)).map(pass -> _)
    }.groupBy(_._1.into)
    passed.toVector.sortBy((slot, _) => (slot.method, slot.index)).flatMap { (slot, passes) =>
      defined.get(slot).toVector.flatMap { parameter =>
        val readings = read(slot)
        if (readings.isEmpty) {
          val by = passes.groupMap(_._2)(_._1.caller).toVector.sortBy(_._1).map { (unit, callers) =>
            s"$unit by ${Finding.listed(callers.distinct.sorted, 3)}"
          }
          Option.when(!parameter.returned && by.sizeIs > 1)(
            s"${parameter.name} is given ${by.mkString(" and ")}; $Passed"
          ).flatMap(Finding.at(nodes, parameter.node, Finding.Rule.MixedTimeUnits, _))
        } else
          readings.toVector match {
            case Vector(Some(unit)) =>
              passes.view.filter(_._2 != unit).flatMap { (pass, found) =>
                Finding.at(
                  nodes,
                  pass.node,
                  Finding.Rule.MixedTimeUnits,
                  s"${pass.caller} passes $found to ${parameter.name}, which reads $unit; $Passed",
                  line = pass.line
                )
              }.toVector
            case _ => Vector.empty
          }
      }
    }
  }
}
