package net.kurobako.bonsai.analysis

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.TypeError
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*

/** Elements of the tuples the methods of the build return that no production call site reads. */
object Tuples {

  /** A tuple result, `wrapper` naming the type around it when the tuple is not the result itself. */
  case class Shape(wrapper: Option[String], arity: Int)

  private val Wrappers = Set(
    "cats.effect.IO",
    "scala.Option",
    "scala.collection.immutable.Vector",
    "scala.util.Either"
  )

  /** The tuple a result type is, or holds in a known wrapper, where the classpath holds every class it names. */
  private[analysis] def shape(tpe: Type)(using Context): Option[Shape] =
    try {
      val dealiased = tpe.widenDealias
      if (defn.isTupleNType(dealiased)) Some(Shape(None, arity(dealiased)))
      else
        dealiased match {
          case AppliedType(constructor, arguments) if Wrappers(Calls.qualified(constructor.typeSymbol)) =>
            val wrapper = Calls.qualified(constructor.typeSymbol)
            arguments.lastOption.filter(inner => defn.isTupleNType(inner.widenDealias)).map(inner =>
              Shape(Some(wrapper), arity(inner.widenDealias))
            )
          case _ => None
        }
    } catch { case _: TypeError => None }

  private def arity(tpe: Type)(using Context): Int = tpe.tupleElementTypes.getOrElse(Nil).size

  /** A method whose result is a tuple, with the line it is declared at, or 0 when unknown. */
  case class Method(
      key: String,
      node: String,
      name: String,
      shape: Shape,
      exported: Boolean,
      line: Int,
      suppressed: Set[String]
  )

  /** The elements of the tuple a call site reads; `None` when it passes the tuple on whole, or where the analysis
    * cannot follow the value.
    */
  case class Site(key: String, read: Option[Set[Int]])

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty)
  }

  /** The tuple-returning methods of the build, and how the calls of each consume the tuple. */
  case class Model(methods: Vector[Method], sites: Vector[Site]) {

    /** The model without the methods of the types `named`, which another declaration of the name stands for. */
    def excluding(named: String => Boolean): Model = copy(methods = methods.filterNot(found => named(found.node)))

    def joined(other: Model): Model = Model(methods ++ other.methods, sites ++ other.sites)
  }

  private def ordinal(index: Int): String = {
    val suffix =
      if (index % 100 >= 11 && index % 100 <= 13) "th"
      else
        index % 10 match {
          case 1 => "st"
          case 2 => "nd"
          case 3 => "rd"
          case _ => "th"
        }
    s"$index$suffix"
  }

  /** The slots of each tuple result that no production call site reads. A method whose calls the analysis cannot
    * follow, that a library exports, or that `javaCalls` shows other code calls, is left alone.
    */
  def findings(
      model: Model,
      nodes: Map[String, Node],
      javaCalls: Map[String, Set[Use]]
  ): Vector[Finding] = {
    val calls = model.sites.groupBy(_.key)
    model.methods.distinct.flatMap { method =>
      val sites  = calls.getOrElse(method.key, Vector.empty)
      val called = sites.nonEmpty && sites.forall(_.read.isDefined) && !method.exported &&
        !javaCalls.getOrElse(method.key, Set.empty).exists(use => !nodes.get(use.node).isTest)
      if (!called) Vector.empty
      else {
        val read = sites.flatMap(_.read).flatten.toSet
        (0 until method.shape.arity).filterNot(read).flatMap { slot =>
          Finding.at(
            nodes,
            method.node,
            Finding.Rule.UnreadTupleElement,
            s"${method.name}: the ${ordinal(slot + 1)} element of its tuple result is never read at any of its " +
              s"${Finding.counted(sites.size, "production call")}; drop it from the result, or read it",
            suppressed = method.suppressed,
            line = method.line
          )
        }
      }
    }
  }
}
