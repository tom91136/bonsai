package net.kurobako.bonsai.analysis

/** Type tests of the `Any` parameter of a private helper that only the fields of known products reach, and that can
  * never match one of those fields.
  */
object TypeTests {

  /** A class named by the classes it derives from, so that disjointness needs no compiler state. */
  case class Atom(name: String, bases: Set[String])

  /** A type test `case x: T`, at `line`, with the runtime types of `T` when its hierarchy is closed. */
  case class Test(shown: String, line: Int, leaves: Vector[Atom])

  /** A private method with one `Any` parameter, and the type tests its body makes on that parameter. */
  case class Method(
      key: String,
      node: String,
      name: String,
      tests: Vector[Test],
      exported: Boolean,
      line: Int,
      suppressed: Set[String]
  )

  /** A case class passed as a row, with the atoms of every type its fields name. */
  case class Row(name: String, shown: String, fields: Vector[Atom])

  /** Where a value passed to a method parameter comes from. */
  @SuppressWarnings(Array("bonsai:identical-cases"))
  enum Origin {

    /** An element of the `productIterator` or `productElement` of a method's `Product` parameter. */
    case Element(method: String, parameter: Int)

    /** A value derived from the `Any` parameter of `method`, as a `map` over an option yields. */
    case Derived(method: String)

    /** A row of the type the given name stands for. */
    case Rows(row: String)

    /** The `Product` parameter of a method. */
    case Parameter(method: String, parameter: Int)

    case Unknown
  }

  /** A value passed to a parameter of a method with an `Any` or `Product` parameter. */
  case class Site(key: String, parameter: Int, origin: Origin)

  /** A method with an `Any` or `Product` parameter whose call sites the rule reads. */
  case class Sink(key: String, node: String, exported: Boolean)

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty, Vector.empty, Vector.empty)
  }

  /** The methods the rule judges, the rows their callers pass, and how the values reach them. */
  case class Model(methods: Vector[Method], rows: Vector[Row], sites: Vector[Site], sinks: Vector[Sink]) {

    /** The model without the methods of the types `named`, which another declaration of the name stands for. */
    def excluding(named: String => Boolean): Model = copy(
      methods = methods.filterNot(method => named(method.node)),
      sinks = sinks.filterNot(sink => named(sink.node))
    )

    def joined(other: Model): Model =
      Model(methods ++ other.methods, rows ++ other.rows, sites ++ other.sites, sinks ++ other.sinks)
  }

  private val Shown = 3

  /** The type tests of a private `Any` helper that no field of the rows reaching it can satisfy. A helper whose calls
    * the analysis cannot follow, that a library exports, or that foreign code calls is left alone.
    */
  def findings(
      model: Model,
      nodes: Map[String, Node],
      foreignCalls: Map[String, Set[Use]]
  ): Vector[Finding] = {
    val grouped = model.rows.groupBy(row => row.name)
    val fields  = grouped.view.mapValues(rows => rows.flatMap(_.fields).distinct).toMap
    val shown   = grouped.view.mapValues(rows => rows.map(_.shown).distinct).toMap
    val sites   = model.sites.groupBy(site => (site.key, site.parameter))
    val sinks   = model.sinks.groupMapReduce(sink => sink.key)(sink => sink.exported)(_ || _)
    val public  = model.methods.groupMapReduce(method => method.key)(method => method.exported)(_ || _)

    def called(key: String): Boolean = foreignCalls.get(key).exists(_.nonEmpty)

    def usable(method: String): Boolean = sinks.get(method).contains(false) && !called(method)

    def resolve(method: String, parameter: Int, seen: Set[(String, Int)]): Option[Set[String]] =
      if (seen((method, parameter)) || !usable(method)) None
      else
        sites.get((method, parameter)) match {
          case None        => None
          case Some(found) =>
            val named: Vector[Option[Set[String]]] = found.map(site =>
              site.origin match {
                case Origin.Rows(row)              => Option.when(fields.contains(row))(Set(row))
                case Origin.Parameter(owner, next) => resolve(owner, next, seen + ((method, parameter)))
                case _                             => None
              }
            )
            if (named.exists(_.isEmpty)) None else Some(named.flatten.flatten.toSet)
        }

    model.methods.distinct.flatMap { method =>
      val calls = sites.getOrElse((method.key, 0), Vector.empty)
      val fed   = calls.exists(_.origin match {
        case Origin.Element(_, _) => true
        case _                    => false
      })
      val named = calls.map(site =>
        site.origin match {
          case Origin.Element(owner, parameter)             => resolve(owner, parameter, Set.empty)
          case Origin.Derived(owner) if owner == method.key => Some(Set.empty)
          case _                                            => None
        }
      )
      if (public.getOrElse(method.key, false) || called(method.key) || !fed || named.isEmpty || named.exists(_.isEmpty))
        Vector.empty
      else {
        val rows   = named.flatMap(_.toVector.flatten).toSet
        val atoms  = rows.toVector.flatMap(fields.getOrElse(_, Vector.empty))
        val listed = rows.toVector.flatMap(shown.getOrElse(_, Vector.empty)).distinct.sorted
        method.tests.filter(test => test.leaves.nonEmpty && test.leaves.forall(leaf => atoms.forall(disjoint(leaf, _))))
          .flatMap(test =>
            Finding.at(
              nodes,
              method.node,
              Finding.Rule.ImpossibleTypeTest,
              s"${method.name}: the type test for ${test.shown} never matches, as every value it tests is a field of " +
                s"${Finding.listed(listed, Shown)}, and no field of them has that type; drop the case",
              suppressed = method.suppressed,
              line = test.line
            )
          )
      }
    }
  }

  /** Whether no value can have both types, as a leaf of a closed hierarchy and a field type share no named type. */
  private def disjoint(leaf: Atom, field: Atom): Boolean =
    !leaf.bases(field.name) && !field.bases(leaf.name)
}
