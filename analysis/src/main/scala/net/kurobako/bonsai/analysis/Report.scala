package net.kurobako.bonsai.analysis

/** Selects the findings to report and decides which fail the build. */
object Report {

  /** The rules a disable entry covers: one by id, or every rule. */
  enum Selector {
    case Named(id: String)
    case All

    def covers(id: String): Boolean = this match {
      case Named(named) => named == id
      case All          => true
    }
  }

  /** Where a disable entry applies: everywhere, or over generated code only. */
  enum Scope {
    case Everywhere
    case Generated
  }

  case class Disable(selector: Selector, scope: Scope) {
    def covers(finding: Finding): Boolean =
      selector.covers(finding.rule.id) && (scope == Scope.Everywhere || finding.node.generated)
  }

  /** The warnings of `failing` rules fail, as do errors except those of `nonfatal` rules, and in either case except
    * findings whose keys are in `baseline`. `disabled` names the findings dropped, by rule and scope.
    */
  case class Options(
      disabled: Set[Disable],
      failing: Set[String],
      baseline: Set[String],
      info: Boolean,
      nonfatal: Set[String] = Set.empty
  )

  /** A reported finding with its level: `error`, `warning` or `info`; `repeat` counts the findings before it with the
    * same id, which it numbers apart.
    */
  case class Line(level: String, finding: Finding, repeat: Int = 0) {
    def failing: Boolean = level == "error"

    def id: String = if (repeat == 0) finding.id else s"${finding.id}-${repeat + 1}"

    def show: String = {
      val node     = finding.node
      val category = if (node.generated) "generated" else "handwritten"
      s"$level\t${finding.rule.id}\t$category\t${node.module}\t${node.name}\t${node.source}:${node.line}\t" +
        s"${Finding.escaped(finding.detail)}\t$id"
    }
  }

  /** Every finding of every rule over an extracted build, the rules read on `parallel` and the findings joined in the
    * order of the rules.
    */
  def findings(
      result: Extraction.Result,
      intended: Intended = Intended(),
      nesting: Nesting.Config = Nesting.Config(),
      parallel: Parallel = Parallel.sequential,
      tiers: Set[String] = Set.empty
  ): Vector[Finding] = {
    val nodes        = result.graph.nodes
    lazy val members = Members.findings(
      result.members,
      nodes,
      result.reach,
      Liveness.testSupport(result.graph, result.reach),
      result.graph.edges,
      result.structures.texts
    )
    lazy val unread =
      members.collect { case finding if finding.rule == Finding.Rule.UnreadField => finding.node.name }.toSet
    val derived = result.algebra.products.collect {
      case product if product.origin == Algebra.Origin.Derived => product.node
    }.toSet
    val rules = Vector[() => Vector[Finding]](
      () => Liveness.findings(result.graph, result.reach),
      () => Algebra.findings(result.algebra, nodes, intended, result.members.boundedFields),
      () => Invariants.findings(result.algebra, nodes),
      () => Smells.findings(result.smells, result.algebra.products, nodes, result.hot, result.graph.edges),
      () => Throwers.findings(result.smells.throwers, nodes, result.members.calls.keySet),
      () => Designs.findings(result.designs, nodes, result.graph.edges),
      () => Structures.findings(result.structures, result.graph),
      () => Downstream.findings(result.structures, result.members, result.graph),
      () => Equality.findings(result.equality, nodes),
      () => Clones.findings(result.clones, nodes, intended, result.graph.edges),
      () => Repetitions.findings(result.repetitions, nodes),
      () => members,
      () => Rounds.findings(result.structures, result.members, result.graph, result.reach),
      () => Bytecode.findings(result.bytecode, nodes, result.hot),
      () => Complexity.findings(result.complexities, nodes, result.hot),
      () => Pipelines.findings(result.pipelines, nodes),
      () => Megamorphic.findings(result.megamorphic, nodes),
      () => Megamorphic.sharedFindings(result.shared, nodes),
      () => Dictionaries.findings(result.dictionaries, nodes),
      () => Affixes.findings(result.affixes, nodes),
      () => CaseParameters.findings(result.caseParameters, nodes),
      () => Tuples.findings(result.tuples, nodes, result.members.calls, unread, derived),
      () => TimeUnits.findings(result.timeUnits, nodes),
      () => Instants.findings(result.instants, nodes, result.members.calls.keySet),
      () => TypeTests.findings(result.typeTests, nodes, result.members.calls),
      () => Purity.findings(result.purity, nodes),
      () => Validators.findings(result.designs, result.purity, nodes),
      () => JavaLints.findings(result.lints, nodes),
      () => Nesting.findings(result.nesting, nesting),
      () => PackagePrivate.findings(result.restricted, nodes, tiers),
      () => OrphanGivens.findings(result.orphans, nodes)
    )
    parallel.map(rules)(_()).flatten
  }

  def apply(findings: Vector[Finding], nodes: Map[String, Node], options: Options): Vector[Line] = {
    // numbered over every finding, so hiding some does not renumber the others
    val sorted    = findings.distinct.sorted
    val baselined = options.baseline.map(Finding.positionless(_))
    val numbering = sorted.foldLeft((Map.empty[String, Int], Vector.empty[(Finding, Int)])) {
      case ((seen, numbered), finding) =>
        val repeat = seen.getOrElse(finding.id, 0)
        (seen.updated(finding.id, repeat + 1), numbered :+ (finding -> repeat))
    }._2
    numbering.view.collect {
      case (finding, repeat)
          if !options.disabled.exists(_.covers(finding)) && !finding.suppressedBy(finding.suppressed) &&
            !suppressed(finding, nodes, Some(finding.node.name)) &&
            (options.info || finding.level != Finding.Level.Info) =>
        val id        = finding.rule.id
        val escalated =
          if (finding.rule.recorded) finding.level == Finding.Level.Error
          else
            (finding.level match {
              case Finding.Level.Error   => !options.nonfatal(id)
              case Finding.Level.Warning => options.failing(id)
              case Finding.Level.Info    => false
            }) && !baselined(Finding.positionless(finding.key))
        val level = if (finding.level == Finding.Level.Info) "info" else "warning"
        Line(if (escalated) "error" else level, finding, repeat)
    }.toVector
  }

  case class Row(key: String, module: String)

  def rows(name: String, text: String): Either[String, Vector[Row]] = {
    val split = text.linesIterator.filter(_.nonEmpty).toVector.map(_.split("\t", -1).toVector)
    if (split.forall(_.size == 4)) Right(split.map(row => Row(row.take(3).mkString("\t"), row(3))))
    else Left(s"$name has a row without a module: delete it and record the baseline again with `bonsaiBaselineWrite`")
  }

  def merge(previous: Vector[Row], lines: Vector[Line], modules: Set[String]): String = {
    val tag     = modules.minOption.getOrElse("")
    val covered = modules + tag
    val kept    = previous.filterNot(row => covered(row.module))
    (kept ++ records(lines, tag)).distinct.map(row => s"${row.key}\t${row.module}").mkString("", "\n", "\n")
  }

  // The findings of the compiler plugin are left out, as no baseline holds them back.
  private def records(lines: Vector[Line], tag: String): Vector[Row] =
    lines.filterNot(_.finding.rule.recorded).map { line =>
      val node = line.finding.node
      Row(line.finding.key, if (node.module.isEmpty) tag else node.module)
    }

  /** The keys a file of one key per line records, such as a baseline or a purity lock. */
  def keys(text: String): Set[String] = text.linesIterator.filter(_.nonEmpty).toSet

  // A suppression on a type covers everything declared inside it.
  @annotation.tailrec
  private def suppressed(finding: Finding, nodes: Map[String, Node], key: Option[String]): Boolean =
    key.flatMap(nodes.get(_)) match {
      case Some(node) => finding.suppressedBy(node.suppressed) || suppressed(finding, nodes, node.outer)
      case None       => false
    }

  object Liveness {

    /** Main definitions no entry point reaches, reported at their outermost unreachable enclosure. A type is reached
      * when the program runs one of its methods or instantiates it.
      */
    def findings(graph: Graph, reach: Reach): Vector[Finding] = {
      val mainNodes = graph.nodes.values.filter(!_.test).toVector
      val support   = testSupport(graph, reach)
      val findings  = mainNodes.collect {
        case node if !reach.live(node.name) =>
          node.name ->
            Finding(Finding.Rule.Unused, node, s"${Finding.simple(node.name)} is unreachable from every entry point")
        case node if !reach.main(node.name) && !support(node.module) =>
          node.name ->
            Finding(Finding.Rule.TestOnly, node, s"${Finding.simple(node.name)} is reachable only from tests")
      }.toMap
      findings.values.filterNot { finding =>
        finding.node.outer.flatMap(findings.get(_)).exists(_.rule == finding.rule)
      }.toVector
    }

    /** The modules whose main code exists to serve tests: no other module's main code uses them, and either other
      * modules' tests do or no root but a test reaches them.
      */
    def testSupport(graph: Graph, reach: Reach): Set[String] = {
      val crossing = for {
        (from, targets) <- graph.edges.toVector
        source          <- graph.nodes.get(from).toVector
        target          <- targets.flatMap(graph.nodes.get(_)) if !target.test && target.module != source.module
      } yield target.module -> source.test
      val usedByMain  = crossing.collect { case (module, false) => module }.toSet
      val usedByTests = crossing.collect { case (module, true) => module }.toSet
      graph.nodes.values.filterNot(_.test).groupBy(_.module).collect {
        case (module, nodes)
            if !usedByMain(module) && (usedByTests(module) || !nodes.exists(node => reach.main(node.name))) =>
          module
      }.toSet
    }
  }
}
