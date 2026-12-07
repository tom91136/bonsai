package net.kurobako.bonsai.collections

import scala.annotation.targetName

/** The methods the laws know, as data, keyed by name. Besides the standard methods, the keys include the pseudo methods
  * that `Chain` describes the lowering to, and the Java front end's stream and factory methods. Some keys stand for
  * what a rewrite leaves, with nothing to run.
  */
object Ops {

  object Cost {

    /** Whether `after` is no worse than `before` in every component. */
    def neverWorse(before: Cost, after: Cost): Boolean = after.measures.zip(before.measures).forall(_ <= _)

    /** Whether `after` is no worse than `before` in every component and better in one. */
    def improves(before: Cost, after: Cost): Boolean =
      neverWorse(before, after) && after.measures.zip(before.measures).exists(_ < _)

    /** The gain of `after` over `before` in passes and intermediate collections, such as "two passes and an
      * intermediate collection become one pass".
      */
    def gain(before: Cost, after: Cost): String =
      s"${passes(before.passes)} and ${intermediates(before.allocations - after.allocations)} become ${passes(after.passes)}"

    private val Words = Vector("no", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")

    private def number(n: Int): String = Words.applyOrElse(n, (_: Int).toString)

    private def passes(n: Int): String = s"${number(n)} ${if (n == 1) "pass" else "passes"}"

    private def intermediates(n: Int): String =
      if (n == 1) "an intermediate collection" else s"${number(n)} intermediate collections"
  }

  /** What running steps costs: `passes` over the elements, `allocations` of collections, how many of the passes stop
    * `early` at a deciding element, `sorts` of n log n steps and `scans`, linear searches made per element, which make
    * the work quadratic.
    */
  case class Cost(passes: Int = 0, allocations: Int = 0, early: Int = 0, sorts: Int = 0, scans: Int = 0) {
    @targetName("plus")
    def +(that: Cost): Cost =
      Cost(
        passes + that.passes,
        allocations + that.allocations,
        early + that.early,
        sorts + that.sorts,
        scans + that.scans
      )

    /** The passes that always run to the end. */
    def full: Int = passes - early

    private def measures: Vector[Int] = Vector(passes, allocations, full, sorts, scans)
  }

  object Op {

    /** How a method treats the elements: `Map` replaces each, `Filter` keeps or drops each, `Flat` replaces each with
      * any number, `Terminal` ends the chain with something that is not a collection, and `Other` is the rest.
      */
    enum Shape {
      case Map, Filter, Flat, Terminal, Other
    }
  }

  /** A method of the collection chains: its `shape`, what it costs on a strict receiver and what it costs `lazily`, on
    * a lazy receiver, where a transformer defers its work to the step that forces it and a terminal does the work it
    * left behind. A `hashed` cost, when there is one, is what the method costs on a keyed or distinct receiver, which
    * it looks up rather than searches. On a single receiver, which holds at most one element, every method costs
    * nothing.
    */
  case class Op(shape: Op.Shape, cost: Cost, lazily: Cost, hashed: Option[Cost] = None) {
    def elementWise: Boolean =
      shape == Op.Shape.Map || shape == Op.Shape.Filter || shape == Op.Shape.Flat
  }

  private val one        = Cost(passes = 1, allocations = 1)
  private val search     = Cost(passes = 1, early = 1)
  private val constant   = Cost()
  private val allocating = Cost(allocations = 1)
  private val pairing    = Cost(passes = 1, allocations = 2)

  private def transformer(shape: Op.Shape, cost: Cost, lazily: Cost = Cost()): Op = Op(shape, cost, lazily)

  private def forced(cost: Cost, lazily: Cost): Op = Op(Op.Shape.Terminal, cost, lazily)

  private val forcing = Cost(passes = 1)
  private val first   = Cost(passes = 1, early = 1)
  private val sorting = Cost(passes = 1, sorts = 1)

  private val allocatingSearch = forced(search.copy(allocations = 1), search.copy(allocations = 1))

  private def lookup(op: Op): Op = op.copy(hashed = Some(constant))

  private val ops: Map[String, Op] = Map(
    "map"              -> transformer(Op.Shape.Map, one),
    "filter"           -> transformer(Op.Shape.Filter, one),
    "filterNot"        -> transformer(Op.Shape.Filter, one),
    "takeWhile"        -> transformer(Op.Shape.Filter, one),
    "dropWhile"        -> transformer(Op.Shape.Filter, one),
    "flatMap"          -> transformer(Op.Shape.Flat, one),
    "collect"          -> transformer(Op.Shape.Flat, one),
    "flatten"          -> transformer(Op.Shape.Other, one),
    "reverse"          -> transformer(Op.Shape.Other, one),
    "take"             -> transformer(Op.Shape.Other, one),
    "drop"             -> transformer(Op.Shape.Other, one),
    "slice"            -> transformer(Op.Shape.Other, one),
    "intersect"        -> transformer(Op.Shape.Other, one),
    "self"             -> transformer(Op.Shape.Other, constant),
    "empty"            -> transformer(Op.Shape.Other, constant),
    "takeRight"        -> transformer(Op.Shape.Other, one),
    "distinct"         -> transformer(Op.Shape.Other, one),
    "zip"              -> transformer(Op.Shape.Other, one),
    "zipWithIndex"     -> transformer(Op.Shape.Other, one),
    "toSet"            -> transformer(Op.Shape.Other, one),
    "toSeq"            -> transformer(Op.Shape.Other, one),
    "toList"           -> transformer(Op.Shape.Other, one),
    "toVector"         -> transformer(Op.Shape.Other, one),
    "toIndexedSeq"     -> transformer(Op.Shape.Other, one),
    "toMap"            -> transformer(Op.Shape.Other, one),
    "unzip"            -> transformer(Op.Shape.Other, pairing),
    "unzip3"           -> transformer(Op.Shape.Other, Cost(passes = 1, allocations = 3)),
    "sorted"           -> transformer(Op.Shape.Other, one.copy(sorts = 1), sorting),
    "sortBy"           -> transformer(Op.Shape.Other, one.copy(sorts = 1), sorting),
    "sortWith"         -> transformer(Op.Shape.Other, one.copy(sorts = 1), sorting),
    "fused"            -> transformer(Op.Shape.Other, one),
    "keys"             -> transformer(Op.Shape.Other, allocating),
    "values"           -> transformer(Op.Shape.Other, allocating),
    "indices"          -> transformer(Op.Shape.Other, allocating),
    "untilSize"        -> transformer(Op.Shape.Other, allocating),
    "toLastIndex"      -> transformer(Op.Shape.Other, allocating),
    "stream"           -> transformer(Op.Shape.Other, constant),
    "streamOf"         -> transformer(Op.Shape.Other, constant),
    "of"               -> transformer(Op.Shape.Other, allocating),
    "asList"           -> transformer(Op.Shape.Other, allocating),
    "unmodifiableList" -> transformer(Op.Shape.Other, pairing),
    "unmodifiableSet"  -> transformer(Op.Shape.Other, pairing),
    "unmodifiableMap"  -> transformer(Op.Shape.Other, pairing),
    "copyOf"           -> transformer(Op.Shape.Other, one),
    "size"             -> forced(constant, forcing),
    "length"           -> forced(constant, forcing),
    "isEmpty"          -> forced(constant, first),
    "nonEmpty"         -> forced(constant, first),
    "isDefined"        -> forced(constant, first),
    "sizeIsZero"       -> forced(constant, forcing),
    "sizeNonZero"      -> forced(constant, forcing),
    "isNone"           -> forced(constant, first),
    "isSome"           -> forced(constant, first),
    "equalsSome"       -> forced(constant, constant),
    "notEqualsSome"    -> forced(constant, constant),
    "get"              -> forced(allocating, allocating),
    "getOrElse"        -> forced(constant, constant),
    "apply"            -> forced(constant, constant),
    "applyLast"        -> forced(constant, constant),
    "lift"             -> forced(allocating, allocating),
    "liftLast"         -> forced(allocating, allocating),
    "fold"             -> forced(forcing, forcing),
    "head"             -> forced(constant, first),
    "last"             -> forced(constant, forcing),
    "headOption"       -> forced(allocating, one.copy(early = 1)),
    "lastOption"       -> forced(allocating, one),
    "_1"               -> forced(constant, constant),
    "_2"               -> forced(constant, constant),
    "_3"               -> forced(constant, constant),
    "count"            -> forced(forcing, forcing),
    "countZero"        -> forced(forcing, forcing),
    "countNonZero"     -> forced(forcing, forcing),
    "foldTrueAnd"      -> forced(forcing, forcing),
    "join"             -> forced(forcing, forcing),
    "joinReduce"       -> forced(forcing, forcing),
    "joinReduceStrict" -> forced(forcing, forcing),
    "stringJoin"       -> forced(forcing, forcing),
    "noneMatch"        -> forced(search, search),
    "min"              -> forced(forcing, forcing),
    "max"              -> forced(forcing, forcing),
    "minBy"            -> forced(forcing, forcing),
    "maxBy"            -> forced(forcing, forcing),
    "exists"           -> forced(search, search),
    "forall"           -> forced(search, search),
    "contains"         -> lookup(forced(search, search)),
    "find"             -> allocatingSearch,
    "findLast"         -> allocatingSearch,
    "collectFirst"     -> allocatingSearch
  )

  def apply(method: String): Option[Op] = ops.get(method)

  /** The methods that apply a function to each element and give a collection. */
  val elementWise: Set[String] = ops.collect { case (method, op) if op.elementWise => method }.toSet

  /** What `step` costs. A method the table does not know costs a pass and a collection. */
  def cost(step: Step): Cost = apply(step.method) match {
    case _ if step.receiver.single => constant
    case Some(op)                  =>
      val receiver = step.receiver
      if (op.shape == Op.Shape.Terminal)
        op.hashed.filter(_ => receiver.keyed || receiver.distinct)
          .getOrElse(if (receiver.strict) op.cost else op.lazily)
      else if (step.result.strict) op.cost
      else op.lazily
    case None => one
  }

  def cost(steps: Seq[Step]): Cost = steps.foldLeft(Cost())((total, step) => total + cost(step))
}
