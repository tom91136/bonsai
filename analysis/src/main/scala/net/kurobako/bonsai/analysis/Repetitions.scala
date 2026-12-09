package net.kurobako.bonsai.analysis

/** Case classes the build builds over and over with the same arguments, and closed expressions it writes at many sites,
  * with the rules that report them.
  */
object Repetitions {

  // A case class wide enough that naming every field at a construction says little.
  private[analysis] val WideFields = 8

  // How often a wide class is built before its repeated arguments are worth a finding.
  private[analysis] val ConstructionSites = 3

  // How often one closed expression is written before it is worth naming once.
  private[analysis] val ExpressionSites = 5

  // How much of an expression's source text a message shows.
  private[analysis] val ShownLength = 120

  private val ShownFields = 8
  private val ShownSites  = 3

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

  /** One written occurrence of a closed expression, which the digest of its key groups with its copies.
    */
  case class Occurrence(
      digest: Long,
      shown: String,
      module: String,
      test: Boolean,
      node: String,
      site: String,
      source: String,
      line: Int,
      suppressed: Set[String]
  )

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty)
  }

  /** The constructions and expression occurrences of a run, and of the runs beside it.
    */
  case class Model(constructions: Vector[Construction], occurrences: Vector[Occurrence]) {
    def joined(other: Model): Model = Model(constructions ++ other.constructions, occurrences ++ other.occurrences)
  }

  def findings(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    (constructing(model, nodes) ++ expressing(model, nodes)).sorted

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

  private def expressing(model: Model, nodes: Map[String, Node]): Vector[Finding] =
    model.occurrences
      .distinctBy(occurrence => (occurrence.module, occurrence.test, occurrence.digest, occurrence.site))
      .groupBy(occurrence => (occurrence.module, occurrence.test, occurrence.digest))
      .toVector
      .collect { case (_, group) if group.sizeIs >= ExpressionSites => group }
      .flatMap { group =>
        val ordered = group.sortBy(occurrence => (occurrence.source, occurrence.line, occurrence.site))
        val first   = ordered.head
        val files   = ordered.map(_.source).distinct
        val others  =
          Finding.listed(ordered.tail.map(occurrence => s"${occurrence.source}:${occurrence.line}"), ShownSites)
        val detail = s"${first.shown} is written at ${ordered.size} sites in ${Finding.counted(files.size, "file")}, " +
          s"such as $others; name it once in a place those sites share, as a method where each site needs its own instance"
        Finding.at(
          nodes,
          first.node,
          Finding.Rule.RepeatedExpression,
          detail,
          suppressed = first.suppressed,
          line = first.line
        )
      }
}
