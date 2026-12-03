package net.kurobako.bonsai.analysis

/** Literals a method of the build adds to an end of its result that a caller strips off again. */
object Affixes {

  enum End(val id: String) {
    case Prefix extends End("prefix")
    case Suffix extends End("suffix")
  }

  /** The literals every result of a method starts and ends with, where it joins them to something else. */
  case class Added(method: String, prefix: Option[String], suffix: Option[String]) {
    def at(end: End): Option[String] = end match {
      case End.Prefix => prefix
      case End.Suffix => suffix
    }

    def common(other: Added): Added =
      Added(method, prefix.filter(other.prefix.contains(_)), suffix.filter(other.suffix.contains(_)))
  }

  /** A call in `caller` that strips `literal` off an end of what the method `target` gives. */
  case class Strip(
      target: String,
      end: End,
      literal: String,
      caller: String,
      node: String,
      line: Int,
      suppressed: Set[String]
  )

  object Model {
    val empty: Model = Model(Map.empty, Vector.empty, Set.empty)
  }

  /** The literals methods add and callers strip, with the members `overridden` somewhere, whose calls may run others.
    */
  case class Model(added: Map[String, Added], strips: Vector[Strip], overridden: Set[String]) {
    def joined(other: Model): Model = Model(
      Maps.join(added, other.added)(_.common(_)),
      strips ++ other.strips,
      overridden ++ other.overridden
    )
  }

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    model.strips.filterNot(strip => model.overridden(strip.target)).flatMap(strip =>
      model.added.get(strip.target).filter(_.at(strip.end).contains(strip.literal)).flatMap(added =>
        Finding.at(
          nodes,
          strip.node,
          Finding.Rule.StrippedAffix,
          s"""${strip.caller} strips the ${strip.end.id} "${strip.literal}" that ${added.method} adds; """ +
            "the literal lives in both places, so share a member that gives the text without it",
          suppressed = strip.suppressed,
          line = strip.line
        )
      )
    )
}
