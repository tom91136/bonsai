package net.kurobako.bonsai.analysis

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.TypeError
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*

/** Elements of the tuples the methods of the build return that no production call site reads. */
object Tuples {

  /** A field of a case-class result: its name, and the node of its accessor when the build declares it. */
  case class Field(name: String, key: Option[String])

  /** The result of a method, `wrapper` naming the type around it when it is not the result itself. */
  sealed trait Shape {
    def wrapper: Option[String]
  }

  /** The elements of a tuple result. */
  case class Elements(wrapper: Option[String], arity: Int) extends Shape

  /** The fields of a case-class result, in declaration order, and the qualified name of the class. */
  case class Fields(wrapper: Option[String], owner: String, fields: Vector[Field]) extends Shape

  private val Wrappers = Set(
    "cats.effect.IO",
    "scala.Option",
    "scala.collection.immutable.Vector",
    "scala.util.Either"
  )

  case class Unwrapped(wrapper: Option[String], inner: Type)

  // The type a result is of, and the wrapper around it when it is one the observer follows.
  def unwrapped(tpe: Type)(using Context): Option[Unwrapped] =
    try {
      val dealiased = tpe.widenDealias
      dealiased match {
        case AppliedType(constructor, arguments) if Wrappers(Calls.qualified(constructor.typeSymbol)) =>
          val wrapper = Calls.qualified(constructor.typeSymbol)
          arguments.lastOption.map(inner => Unwrapped(Some(wrapper), inner.widenDealias))
        case _ => Some(Unwrapped(None, dealiased))
      }
    } catch { case _: TypeError => None }

  // The tuple a result type is, or holds in a known wrapper, where the classpath holds every class it names.
  def shape(tpe: Type)(using Context): Option[Shape] =
    unwrapped(tpe).flatMap { case Unwrapped(wrapper, inner) =>
      Option.when(defn.isTupleNType(inner))(Elements(wrapper, arity(inner)))
    }

  private def arity(tpe: Type)(using Context): Int = tpe.tupleElementTypes.getOrElse(Nil).size

  /** A method whose result is a tuple, with the line it is declared at, or 0 when unknown, and whether its own body
    * builds the case-class result rather than only returning an existing value.
    */
  case class Method(
      key: String,
      node: String,
      name: String,
      shape: Shape,
      exported: Boolean,
      line: Int,
      suppressed: Set[String],
      builds: Boolean = true
  )

  /** The elements of the tuple a call site reads; `None` when it passes the tuple on whole, or where the analysis
    * cannot follow the value.
    */
  case class Site(key: String, read: Option[Set[Int]])

  /** How the build uses the values of a case class with one field: the selections of that field, and whether a use
    * reads the value some other way. `methods` are the signatures the class crosses, `argued` holds when a call or a
    * given takes it as a type argument, and `plain` when it has nothing the compiler did not generate.
    */
  case class Wrapper(
      cls: String,
      node: String,
      field: String,
      fieldType: String,
      selected: Int = 0,
      escaped: Boolean = false,
      matched: Boolean = false,
      argued: Boolean = false,
      methods: Set[String] = Set.empty,
      plain: Boolean = true
  ) {
    def merge(other: Wrapper): Wrapper = Wrapper(
      cls,
      node,
      field,
      fieldType,
      selected + other.selected,
      escaped || other.escaped,
      matched || other.matched,
      argued || other.argued,
      methods ++ other.methods,
      plain && other.plain
    )
  }

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty)
  }

  /** The tuple-returning methods of the build, and how the calls of each consume the tuple. */
  case class Model(
      methods: Vector[Method],
      sites: Vector[Site],
      wrappers: Vector[Wrapper] = Vector.empty
  ) {

    /** The model without the methods of the types `named`, which another declaration of the name stands for. */
    def excluding(named: String => Boolean): Model = copy(
      methods = methods.filterNot(found => named(found.node)),
      wrappers = wrappers.filterNot(found => named(found.node))
    )

    def joined(other: Model): Model = Model(methods ++ other.methods, sites ++ other.sites, wrappers ++ other.wrappers)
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
    * follow, that a library exports, or that `javaCalls` shows other code calls, is left alone. A case-class result is
    * treated alike, with `unread` naming the fields `unread-field` already reports for their whole class. A one-field
    * case class every use of which reads its field is reported as a wrapper, unless `derived` names its node as one a
    * derivation builds.
    */
  def findings(
      model: Model,
      nodes: Map[String, Node],
      javaCalls: Map[String, Set[Use]],
      unread: Set[String],
      derived: Set[String]
  ): Vector[Finding] = {
    val calls   = model.sites.groupBy(_.key)
    val results = model.methods.distinct.flatMap { method =>
      val sites  = calls.getOrElse(method.key, Vector.empty)
      val called = sites.nonEmpty && sites.forall(_.read.isDefined) && !method.exported &&
        !javaCalls.getOrElse(method.key, Set.empty).exists(use => !nodes.get(use.node).isTest)
      if (!called) Vector.empty
      else {
        val read = sites.flatMap(_.read).flatten.toSet
        method.shape match {
          case Elements(_, arity) =>
            (0 until arity).filterNot(read).flatMap { slot =>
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
          case Fields(_, owner, fields) =>
            val kept         = fields.indices.filter(read).map(fields(_).name)
            val unreadFields = fields.indices
              .filterNot(read)
              .filterNot(index => fields(index).key.exists(unread))
              .map(fields(_).name)
            if (!method.builds || kept.isEmpty || unreadFields.isEmpty) Vector.empty
            else {
              val typeName = Finding.simple(owner)
              Finding.at(
                nodes,
                method.node,
                Finding.Rule.PartlyReadResult,
                s"${method.name}: its callers read only fields ${kept.mkString(", ")} of $typeName, and " +
                  s"${unreadFields.mkString(", ")} ${if (unreadFields.sizeIs == 1) "is" else "are"} computed and " +
                  s"never read from this result; stop computing ${if (unreadFields.sizeIs == 1) "it" else "them"}, " +
                  s"or return a smaller type",
                suppressed = method.suppressed,
                line = method.line
              ).toVector
            }
        }
      }
    }
    val wrappers = model.wrappers.groupBy(_.cls).values.toVector.map(_.reduce((left, right) => left.merge(right)))
      .sortBy(_.cls)
    results ++ wrappers.flatMap { wrapper =>
      if (
        wrapper.plain && wrapper.selected > 0 && !wrapper.escaped && !wrapper.matched && !wrapper.argued &&
        wrapper.methods.sizeCompare(1) <= 0 && !derived(wrapper.node)
      )
        Finding.at(
          nodes,
          wrapper.node,
          Finding.Rule.SingleFieldWrapper,
          s"every use of ${Finding.simple(wrapper.cls)} reads its only field ${wrapper.field}, so pass the " +
            s"${wrapper.fieldType} itself"
        )
      else Vector.empty
    }
  }
}
