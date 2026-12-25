package net.kurobako.bonsai.analysis

/** Comparisons of a reading of a clock finer than a millisecond with an instant truncated to milliseconds or coarser,
  * which can order two events of one millisecond wrongly.
  */
object Instants {

  enum Origin {
    case Clock
    case Truncated
    case Unknown
    case Field(product: String, name: String)
    case Parameter(slot: Dictionaries.Slot)
    case Result(method: String)
  }

  /** A method of the build, by its key and the one class files give it, with the keys of those it overrides. */
  case class Method(key: String, compiled: Option[String], overridden: Vector[String])

  case class Comparison(
      left: Set[Origin],
      right: Set[Origin],
      operator: String,
      caller: String,
      node: String,
      line: Int
  )

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty, Vector.empty, Vector.empty, Set.empty, Vector.empty)
  }

  case class Model(
      fields: Vector[((String, String), Set[Origin])],
      results: Vector[(String, Set[Origin])],
      passes: Vector[(Dictionaries.Slot, Set[Origin])],
      methods: Vector[Method],
      invoked: Set[String],
      comparisons: Vector[Comparison]
  ) {
    def joined(other: Model): Model = Model(
      fields ++ other.fields,
      results ++ other.results,
      passes ++ other.passes,
      methods ++ other.methods,
      invoked ++ other.invoked,
      comparisons ++ other.comparisons
    )
  }

  def findings(model: Model, nodes: Map[String, Node], javaCalls: collection.Set[String]): Vector[Finding] = {
    val fields  = model.fields.groupMap((field, _) => Origin.Field(field._1, field._2))(_._2)
    val passed  = model.passes.groupMap((slot, _) => Origin.Parameter(slot))(_._2)
    val results = model.results.groupMapReduce(_._1)(_._2)(_ ++ _)
    val methods = model.methods.map(method => method.key -> method).toMap

    def external(method: Method): Boolean = method.compiled.exists(javaCalls)

    // whether a call the build does not show, or one through an overridden method, may reach the method `key`
    def open(key: String): Boolean = methods.get(key).forall(method =>
      external(method) ||
        method.overridden.exists(base => model.invoked(base) || methods.get(base).forall(external(_)))
    )

    def contributions(node: Origin): Vector[Set[Origin]] = node match {
      case field: Origin.Field                => fields.getOrElse(field, Vector.empty)
      case parameter @ Origin.Parameter(slot) =>
        passed.getOrElse(parameter, Vector.empty) ++ Option.when(open(slot.method))(Set(Origin.Unknown))
      case _ => Vector.empty
    }

    def held(origin: Origin): Boolean = origin match {
      case Origin.Field(_, _) | Origin.Parameter(_) => true
      case _                                        => false
    }

    // `origins` with each method result replaced by what the method returns
    def expanded(origins: Set[Origin]): Set[Origin] =
      Reachable.from(origins) {
        case Origin.Result(method) => results.getOrElse(method, Set(Origin.Unknown))
        case _                     => Set.empty[Origin]
      }.filter {
        case Origin.Result(_) => false
        case _                => true
      }

    def precision(origins: Set[Origin], known: Map[Origin, Origin]): Option[Origin] = {
      val found = expanded(origins).flatMap(origin => if (held(origin)) known.get(origin) else Some(origin))
      if (found.sizeIs > 1) Some(Origin.Unknown) else found.headOption
    }

    // a build that reads a field back truncated may compare any instance of it so, while a parameter is what every call
    // of it passes
    def settle(node: Origin, stored: Vector[Origin]): Origin = node match {
      case Origin.Field(_, _) =>
        if (stored.contains(Origin.Truncated)) Origin.Truncated
        else if (stored.nonEmpty && stored.forall(_ == Origin.Clock)) Origin.Clock
        else Origin.Unknown
      case _ => if (stored.distinct.sizeIs == 1) stored.head else Origin.Unknown
    }

    def sources(node: Origin): Set[Origin] = contributions(node).flatMap(expanded(_)).filter(held(_)).toSet

    val compared = model.comparisons.flatMap(comparison => expanded(comparison.left) ++ expanded(comparison.right))
    val needed   = Reachable.from(compared.filter(held(_)))(sources(_)).map(node => node -> sources(node)).toMap
    val leading  = needed.keys.map(node => node -> Reachable.from(Vector(node))(needed(_))).toMap
    // the nodes that are copied into each other hold the same instants, so they settle together, after those they are
    // copied from, which lead to fewer
    val settled = leading.keys.toVector.sortBy(leading(_).size).foldLeft(Map.empty[Origin, Origin]) { (known, node) =>
      if (known.contains(node)) known
      else {
        val cycle  = leading(node).filter(leading(_).contains(node))
        val stored = cycle.toVector.flatMap(contributions(_)).flatMap(precision(_, known))
        known ++ cycle.map(member => member -> settle(member, stored))
      }
    }

    val mixed = Set(Option(Origin.Clock), Option(Origin.Truncated))
    model.comparisons.distinct.view.filter(comparison =>
      Set(precision(comparison.left, settled), precision(comparison.right, settled)) == mixed
    ).flatMap(comparison =>
      Finding.at(
        nodes,
        comparison.node,
        Finding.Rule.MixedInstantPrecision,
        s"${comparison.caller} compares a clock reading with a truncated instant by ${comparison.operator}, so two " +
          "events of one millisecond can seem out of order; truncate the reading to the same unit",
        level = Finding.Level.Info,
        line = comparison.line
      )
    ).toVector
  }
}
