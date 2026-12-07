package net.kurobako.bonsai.collections

import Law.*

/** The laws of collection chains, which the normaliser applies to a chain to find cheaper forms of it. */
object Laws {

  /** The ids of the laws, which the tools that report what they find name their checks by. */
  val ids: Vector[String] = Catalogue.laws.map(_.id).distinct

  /** The ids of the laws that read as Java, which the javac plugin reports under. */
  val javaIds: Vector[String] = Catalogue.laws.filter(_.java.isDefined).map(_.id).distinct

  private case class Found(hit: Hit, order: Int, outcome: Outcome, speaks: Boolean)

  private type Index = Map[String, Vector[(Law, Int)]]

  private def byFirstMethod(laws: Vector[(Law, Int)]): Index =
    laws.flatMap((law, order) => law.pattern.head.toVector.map(_ -> (law, order))).groupMap(_._1)(_._2)

  private val Passes: Map[OptionFold, Vector[Index]] = OptionFold.values.map { fold =>
    val (adviceLaws, exactLaws) =
      Catalogue.laws.zipWithIndex.filter(_._1.spelling.forall(_ == fold)).partition(_._1.advice)
    fold -> Vector(byFirstMethod(exactLaws), byFirstMethod(adviceLaws))
  }.toMap

  /** What the laws find for `chain`, as non-overlapping outcomes in the order of their steps, with the default of an
    * option spelled as `fold` says.
    */
  def outcomes(chain: Chain, fold: OptionFold = OptionFold.Default): Vector[Outcome] = {
    val (_, chosen) = Passes(fold).foldLeft((Set.empty[Int], Vector.empty[Found])) { case ((taken, chosen), index) =>
      val picked = choose(find(chain, index, !taken(_)))
      (taken ++ picked.flatMap(found => found.hit.from until found.hit.until), chosen ++ picked)
    }
    chosen.filter(_.speaks).sortBy(_.hit.from).map(_.outcome)
  }

  private def find(chain: Chain, index: Index, free: Int => Boolean): Vector[Found] =
    for {
      (step, from) <- chain.steps.zipWithIndex
      (law, order) <- index.getOrElse(step.method, Vector.empty)
      hit          <- law.hit(chain, from, free)
    } yield Found(hit, order, law.outcome(hit), law.speaks(hit))

  private def choose(found: Vector[Found]): Vector[Found] = {
    val (_, chosen) = found.sortBy(f => (-f.hit.steps.size, f.hit.from, f.order))
      .foldLeft((Set.empty[Int], Vector.empty[Found])) { case ((covered, chosen), next) =>
        val span = next.hit.from until next.hit.until
        if (span.exists(covered)) (covered, chosen) else (covered ++ span, chosen :+ next)
      }
    chosen
  }
}
