package net.kurobako.bonsai.analysis

/** Parameters named one by one after the cases of an enum, which a collection keyed by the enum states at once. */
object CaseParameters {

  case class Case(enumeration: String, name: String)

  case class Parameter(name: String, shape: String)

  /** A construction of a case class, with the enum cases each argument refers to, and none where a copy keeps the
    * parameter as it is.
    */
  case class Construction(
      product: String,
      node: String,
      parameters: Vector[Parameter],
      arguments: Vector[Option[Set[Case]]],
      test: Boolean,
      suppressed: Set[String]
  )

  object Model {
    val empty: Model = Model(Vector.empty, Map.empty)
  }

  /** The constructions, and the cases of the enums their arguments refer to. */
  case class Model(constructions: Vector[Construction], enumerations: Map[String, Vector[String]]) {
    def joined(other: Model): Model =
      Model(constructions ++ other.constructions, enumerations ++ other.enumerations)
  }

  private val Shown = 8

  private case class Named(parameter: String, index: Int, member: String, suffix: String, shape: String)

  // the case name starts the parameter name, and a capital starts the rest
  private def suffix(parameter: String, member: String): Option[String] =
    Option.when(
      parameter.length > member.length && parameter.regionMatches(true, 0, member, 0, member.length) &&
        parameter.charAt(member.length).isUpper
    )(parameter.substring(member.length))

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    model.constructions.groupBy(_.product).toVector.sortBy(_._1).flatMap { (product, sites) =>
      val declared = sites.head
      val aligned  = sites.filter(_.parameters == declared.parameters)
      val tested   = aligned.forall(_.test)
      val referred = aligned.flatMap(_.arguments.flatten.flatten.map(_.enumeration)).distinct.sorted
      referred.flatMap { enumeration =>
        val members = model.enumerations.getOrElse(enumeration, Vector.empty)
        val named   = for {
          (parameter, index) <- declared.parameters.zipWithIndex
          member             <- members
          rest               <- suffix(parameter.name, member)
        } yield Named(parameter.name, index, member, rest, parameter.shape)
        def proven(found: Named): Boolean = {
          val own    = Set(Case(enumeration, found.member))
          val passed = aligned.flatMap(_.arguments(found.index))
          passed.nonEmpty && passed.forall(_.filter(_.enumeration == enumeration) == own)
        }
        named.groupBy(found => (found.suffix, found.shape)).toVector.sortBy(_._2.head.index).flatMap { (key, group) =>
          Option.when(group.map(_.member).distinct.size == group.size && group.size > 1 && group.forall(proven(_))) {
            val missing = members.filterNot(member => named.exists(f => f.member == member && f.suffix == key._1))
            val short   = Finding.simple(enumeration)
            val lacking = if (missing.isEmpty) "" else s", missing ${Finding.listed(missing, Shown)}"
            s"${Finding.simple(product)}: ${Finding.listed(group.map(_.parameter), Shown)} name the cases of $short " +
              s"one by one$lacking; a Set or Map keyed by $short covers every case"
          }.flatMap(
            Finding.at(
              nodes,
              declared.node,
              Finding.Rule.ParameterPerCase,
              _,
              onlyTests = tested,
              suppressed = declared.suppressed
            )
          )
        }
      }
    }
}
