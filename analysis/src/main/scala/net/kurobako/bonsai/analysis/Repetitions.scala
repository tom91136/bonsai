package net.kurobako.bonsai.analysis

/** Case classes the build builds over and over with the same arguments, with the rule that reports them.
  */
object Repetitions {

  // A case class wide enough that naming every field at a construction says little.
  private[analysis] val WideFields = 8

  // How often a wide class is built before its repeated arguments are worth a finding.
  private[analysis] val ConstructionSites = 3

  private val ShownFields = 8

  /** A construction of a case class that names every field, with the key of each argument's expression, and where it
    * happens.
    */
  case class Construction(
      product: String,
      node: String,
      fields: Vector[String],
      arguments: Vector[String],
      site: String,
      test: Boolean,
      suppressed: Set[String]
  )

  object Model {
    val empty: Model = Model(Vector.empty)
  }

  /** The constructions of a run, and of the runs beside it.
    */
  case class Model(constructions: Vector[Construction]) {
    def joined(other: Model): Model = Model(constructions ++ other.constructions)
  }

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    constructing(model, nodes).sorted

  private def constructing(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    model.constructions
      .filterNot(_.test)
      .distinctBy(construction => (construction.product, construction.site))
      .groupBy(_.product)
      .toVector
      .sortBy(_._1)
      .flatMap { (product, all) =>
        val fields = all.head.fields
        val sites  = all.filter(_.fields == fields)
        if (fields.size >= WideFields && sites.size >= ConstructionSites) {
          val constant =
            fields.indices.filter(index => sites.map(_.arguments(index)).distinct.sizeIs == 1).toVector
          if (constant.size * 2 >= fields.size) {
            val names  = Finding.listed(constant.map(index => fields(index)), ShownFields)
            val detail = s"${Finding.simple(product)} is built at ${sites.size} sites that each name all " +
              s"${fields.size} fields, ${constant.size} of them with the same value every time ($names); " +
              "give those fields defaults or add a factory that takes the fields that vary"
            Finding.at(
              nodes,
              all.head.node,
              Finding.Rule.RepeatedConstruction,
              detail,
              suppressed = all.head.suppressed
            )
          } else None
        } else None
      }
}
