package net.kurobako.bonsai.analysis

import java.nio.file.Path
import scala.util.matching.Regex

/** Liveness and visibility of the methods and values of build classes, from every reference in the build. */
object Members {

  /** A member with the uses that reference it from outside its own body.
    *
    * `inherited` holds when a member it overrides is referenced or declared outside the build, so calls can reach it
    * through dynamic dispatch; `rooted` when it overrides a member of the build, which is reported instead; `constant`
    * when it is a `var` nothing assigns after initialisation; `detachable` when it is a member of an object that names
    * nothing else of the object; `field` when it is a parameter of a case class; `unlisted` when it is of the kind a
    * collection of its siblings registers and no such collection lists it; `alias` when it is a type alias, `key` is
    * the key `Keys` gives the method that stands for it, and `line` is where it is declared, or 0 when unknown; `bases`
    * are the members it overrides, `derived` when it is a field of a class whose derived instances read it, `tuning`
    * when it is a public number or duration held by a `val` of an object, and `bounded` when the build combines the
    * field with `min` or `max`, so an end of its type's range is a real bound, and `opaque` holds the owners of the
    * opaque type aliases its signature names, outside which they are not transparent.
    */
  case class Member(
      name: String,
      node: String,
      users: Set[Use],
      inherited: Boolean,
      rooted: Boolean,
      overriding: Boolean,
      deferred: Boolean,
      public: Boolean,
      constant: Boolean,
      detachable: Boolean,
      test: Boolean,
      suppressed: Set[String],
      field: Boolean = false,
      unlisted: Boolean = false,
      alias: Boolean = false,
      key: Option[String] = None,
      line: Int = 0,
      bases: Vector[String] = Vector.empty,
      derived: Boolean = false,
      tuning: Boolean = false,
      bounded: Boolean = false,
      opaque: Set[String] = Set.empty,
      lines: Int = 0
  ) {
    def short: String = Finding.short(name)
  }

  /** A named given; `named` holds when some code refers to it by name rather than through given resolution. */
  case class Given(
      name: String,
      node: String,
      named: Boolean,
      suppressed: Set[String]
  )

  /** A visible type declared inside another, with the nodes that reference it; `exposed` when a visible signature
    * outside the type names it, which the compiler forbids for private types.
    */
  case class Nested(node: String, outer: String, users: Set[String], exposed: Boolean)

  object Model {
    val empty: Model = Model(Vector.empty, Vector.empty, Vector.empty)
  }

  /** The uses of methods by the code of other languages, which the sources of the members do not hold, by the key of
    * the method called.
    */
  case class Model(
      members: Vector[Member],
      givens: Vector[Given],
      nested: Vector[Nested],
      calls: Map[String, Set[Use]] = Map.empty
  ) {

    /** The qualified names of the fields the build keeps within a bound with `min` or `max`. */
    def boundedFields: Set[String] = members.collect { case member if member.bounded => member.name }.toSet

    /** The model without the members of the types `named`, which another declaration of the name stands for. */
    def excluding(named: String => Boolean): Model = copy(
      members = members.filterNot(found => named(found.node)),
      givens = givens.filterNot(found => named(found.node)),
      nested = nested.filterNot(found => named(found.node))
    )

    /** The model with the members of the types `named` kept where they stand. */
    def pinned(named: String => Boolean): Model =
      copy(members = members.map(found => if (named(found.node)) found.copy(detachable = false) else found))

    def joined(other: Model): Model = Model(
      members ++ other.members,
      givens ++ other.givens,
      nested ++ other.nested,
      Maps.join(calls, other.calls)(_ ++ _)
    )

    /** The model with the uses and assignments of the whole build, which a run of part of it cannot see, and the nodes
      * that reference each node.
      */
    def observed(
        usage: Map[String, Set[Use]],
        assigned: Set[String],
        incoming: Map[String, Vector[String]]
    ): Model = copy(
      members = members.map(member =>
        member.copy(
          users = member.users ++ usage.getOrElse(member.name, Set.empty),
          inherited = member.inherited || member.bases.exists(base => usage.get(base).exists(_.nonEmpty)),
          constant = member.constant && !assigned(member.name)
        )
      ),
      nested = nested.map(inner => inner.copy(users = inner.users ++ incoming.getOrElse(inner.node, Vector.empty)))
    )
  }

  /** Members of live nodes; members of unreachable types are covered by the type-level liveness findings. A member is
    * used when a use that `reach` runs references it. The members of a type a live macro reads by reflection are used.
    * `texts` holds the SQL text of the build with the node holding it, which reads a field by naming its column.
    */
  def findings(
      model: Model,
      nodes: Map[String, Node],
      reach: Reach,
      support: Set[String] = Set.empty,
      edges: Map[String, Set[String]] = Map.empty,
      texts: Vector[(String, String)] = Vector.empty,
      bodies: Map[Use, Set[String]] = Map.empty
  ): Vector[Finding] = {
    val (derived, plain) = prepared(model, reach)
    val live             = reach.live(_)
    anonymous(model.givens, nodes, live) ++ hidden(model.nested, nodes, live) ++
      grouped(visibility(plain, nodes, reach, support)) ++ unselected(derived, nodes, live, support, edges, texts) ++
      misplaced(plain, nodes, live, edges, bodies).map(_.finding) ++ drifted(plain, nodes, live) ++
      hiding(plain, nodes, reach)
  }

  // The members of a run as its uses and reach leave them, split into the fields of derived shapes and the rest.
  private def prepared(model: Model, reach: Reach): (Vector[Member], Vector[Member]) = {
    val written = model.members.map(member =>
      member.copy(
        users = member.users ++ member.key.flatMap(model.calls.get(_)).getOrElse(Set.empty),
        inherited = member.inherited || reach.reflected(member.node)
      )
    )
    written.partition(_.derived)
  }

  // The members the placement rule would move to another type, from the model of one run.
  private[analysis] def placement(model: Model, graph: Graph, reach: Reach): Vector[Moves.Offered] = {
    val (_, plain) = prepared(model, reach)
    misplaced(plain, graph.nodes, node => reach.live(node), graph.edges, graph.bodies)
  }

  private val Shown = 6

  private def snake(name: String): String =
    name.replaceAll("([A-Z]+)([A-Z][a-z])", "$1_$2")
      .replaceAll("([a-z0-9])([A-Z])", "$1_$2")
      .toLowerCase(java.util.Locale.ROOT)

  // Whether `text` names `field` as a whole identifier, in either of the forms a database column takes.
  private def names(text: String, field: String): Boolean =
    Vector(field, snake(field)).distinct.exists { form =>
      s"(?i)(?<![A-Za-z0-9_])${Regex.quote(form)}(?![A-Za-z0-9_])".r.findFirstIn(text).isDefined
    }

  private def at(
      nodes: Map[String, Node],
      member: Member,
      rule: Finding.Rule,
      detail: String,
      level: Finding.Level = Finding.Level.Warning
  ): Option[Finding] =
    Finding.at(nodes, member.node, rule, detail, level).map(finding =>
      if (member.line > 0) finding.copy(node = finding.node.copy(line = member.line)) else finding
    )

  // A type alias beside a value of its name, as a top-level alias pair is, shares one node with it.
  private def unreferenced(member: Member, values: Map[(String, String), Member]): String =
    values.get(member.node -> member.name).filter(_ => member.alias) match {
      case Some(value) =>
        val used = if (value.users.nonEmpty || value.inherited) "; the value of that name is" else ""
        s"the type alias ${member.short} is never referenced$used"
      case None if member.users.nonEmpty => s"${member.short} is referenced only from code nothing reaches"
      case None                          => s"${member.short} is never referenced"
    }

  // Members of one type that only tests use say the same of the type, as of a builder only tests drive, so they are
  // one finding.
  private def grouped(findings: Vector[Finding]): Vector[Finding] = {
    val (tested, others) = findings.partition(_.rule == Finding.Rule.TestOnlyMember)
    others ++ tested.groupBy(_.node.name).toVector.sortBy(_._1).flatMap {
      case (_, Vector(single)) => Vector(single)
      case (owner, several)    =>
        val members = several.map(_.detail.stripSuffix(" is reachable only from tests")).sorted
        Vector(
          several.minBy(finding => (finding.node.line, finding.detail)).copy(detail =
            s"${members.size} members of ${Finding.simple(owner)} are reachable only from tests: " +
              Finding.listed(members, Shown)
          )
        )
    }
  }

  private def visibility(
      members: Vector[Member],
      nodes: Map[String, Node],
      reach: Reach,
      support: Set[String]
  ): Vector[Finding] = {
    val values          = members.collect { case member if !member.alias => (member.node, member.name) -> member }.toMap
    def tests(use: Use) = nodes.get(use.node).isTest || !reach.mainUse(use)
    members.view.filter(member => !member.test && reach.live(member.node)).flatMap {
      member =>
        val running = member.users.filter(reach.liveUse(_))
        val used    = running.exists(!_.feeding) || member.inherited
        val access  =
          if (!used)
            Option.unless(member.rooted || drifting(member))(
              if (!member.field) unreferenced(member, values)
              else if (running.isEmpty) s"${member.short} is a field nothing reads; remove it, or read it"
              else s"${member.short} is a field read only to compute its own next value; remove it, or read it"
            ).flatMap(
              at(nodes, member, if (member.field) Finding.Rule.UnreadField else Finding.Rule.UnusedMember, _)
            )
          else if (!member.inherited && running.forall(tests(_)))
            at(nodes, member, Finding.Rule.TestOnlyMember, s"${member.short} is reachable only from tests")
              .filterNot(found => support(found.node.module))
          else
            Option.when(
              member.public && !member.overriding && !member.deferred && !member.inherited &&
                member.users.forall(user => Node.within(nodes, user.node, member.node))
            )(s"${member.short} is referenced only by its own type and companion; it can be private")
              .flatMap(at(nodes, member, Finding.Rule.WeakerAccess, _, Finding.Level.Info))
        val mutability = Option.when(used && member.constant)(s"${member.short} is never reassigned; it can be a val")
          .flatMap(at(nodes, member, Finding.Rule.VarCouldBeVal, _))
        (access ++ mutability).filterNot(_.suppressedBy(member.suppressed))
    }.toVector
  }

  // Fields of derived shapes that no code but tests selects. Their instances read them whatever the build does, so
  // only a reason outside the build keeps them. A shape that no main code selects a field of, and that no other module
  // refers to, is left out: the build writes it as a whole for a reader outside. Raw SQL in a string reads a column
  // without selecting a field, so a field the module's SQL text names is read too.
  private def unselected(
      fields: Vector[Member],
      nodes: Map[String, Node],
      live: String => Boolean,
      support: Set[String],
      edges: Map[String, Set[String]],
      texts: Vector[(String, String)]
  ): Vector[Finding] = {
    def main(node: String)      = !nodes.get(node).isTest
    def selected(field: Member) = field.inherited || field.users.exists(use => !use.feeding && main(use.node))
    val read                    = fields.view.filter(selected(_)).map(_.node).toSet
    lazy val shared             = (for {
      (from, targets) <- edges.view
      source          <- nodes.get(from).filterNot(_.test).view
      target          <- targets if nodes.get(target).exists(_.module != source.module)
    } yield target).toSet
    val sql = texts.flatMap((text, key) => nodes.get(key).filterNot(_.test).map(_.module -> text)).groupMap(_._1)(_._2)
    fields.view.filter(field =>
      !field.test && !field.rooted && !selected(field) && live(field.node) &&
        (read(field.node) || shared(field.node))
    ).flatMap { field =>
      val (feeding, selects) = field.users.partition(_.feeding)
      val supporting         = selects.nonEmpty && nodes.get(field.node).exists(node => support(node.module))
      val selecting          =
        if (selects.nonEmpty) "only test code selects"
        else if (feeding.nonEmpty) "is selected only to compute its own next value"
        else "nothing selects"
      val module    = nodes.get(field.node).fold("")(_.module)
      val bySql     = sql.getOrElse(module, Vector.empty).exists(names(_, Finding.simple(field.name)))
      val unchecked =
        if (sql.contains(module)) "; no SQL string of the module names it either" else ""
      Option.unless(supporting || bySql)(
        s"${field.short} is a field of a derived shape that $selecting; a client outside the build may read it, so " +
          s"keeping it needs a reason$unchecked"
      ).flatMap(at(nodes, field, Finding.Rule.UnselectedField, _)).filterNot(_.suppressedBy(field.suppressed))
    }.toVector
  }

  // Constants that only one method of production code reads, which tests read as well to work out what that method
  // gives. They are the method's parameters, which a caller or a test could then choose.
  private def hiding(members: Vector[Member], nodes: Map[String, Node], reach: Reach): Vector[Finding] = {
    val methods = members.flatMap(member => member.key.map(_ -> member)).toMap
    members.view.filter(member =>
      member.tuning && member.public && !member.test && !member.overriding && !member.inherited &&
        reach.live(member.node) && nodes.get(member.node).exists(!_.exported)
    ).flatMap { constant =>
      val users                   = constant.users.filterNot(_.feeding)
      val (tests, production)     = users.partition(use => nodes.get(use.node).isTest)
      val readers                 = production.filter(reach.mainUse(_)).map(_.method)
      val reading: Option[Member] = readers.toVector match {
        case Vector(Some(key)) if tests.nonEmpty => methods.get(key)
        case _                                   => None
      }
      reading.filter(method => !method.overriding && !method.rooted && !method.inherited && !method.deferred).flatMap {
        method =>
          at(
            nodes,
            constant,
            Finding.Rule.HiddenParameter,
            s"${constant.short} is read only by ${method.short} in production code, and by tests; make it a " +
              s"parameter of ${method.short} that defaults to ${constant.short}",
            Finding.Level.Info
          ).filterNot(_.suppressedBy(constant.suppressed))
      }
    }.toVector
  }

  private def versioned(root: Path, shared: Path): Boolean =
    root.getParent == shared.getParent && Option(shared.getFileName).exists(name =>
      Option(root.getFileName).exists(_.toString.startsWith(s"$name-"))
    )

  // Members of objects that need nothing else of their object and that one other type of the build uses, and nothing
  // else, not even their own object. Members of one name that the type reads from several objects stay, as it has room
  // for one of them, and so does a member in a source directory the build keeps for one version beside that of its
  // user, as `scala-3` is beside `scala`: every version has its own. A member whose own references already lead from
  // the destination back to it would close a cycle, so it stays too.
  private[analysis] def misplaced(
      members: Vector[Member],
      nodes: Map[String, Node],
      live: String => Boolean,
      edges: Map[String, Set[String]],
      bodies: Map[Use, Set[String]]
  ): Vector[Moves.Offered] = {
    lazy val files                                 = Smells.fileEdges(nodes, edges)
    def depends(from: String, to: String): Boolean =
      from == to || Graph.reachable(files.getOrElse(_, Set.empty), Set(from))(to)
    def closesCycle(member: Member, user: String): Boolean = {
      val destination = nodes(user).source
      member.key.exists(key =>
        bodies.exists((use, targets) =>
          use.method.contains(key) && targets.exists(target =>
            nodes.get(target).exists(node => node.source != destination && depends(node.source, destination))
          )
        )
      )
    }
    val moves = members.filter(member =>
      member.detachable && member.public && !member.test && !member.overriding &&
        !member.inherited && live(member.node)
    ).flatMap { member =>
      member.users.map(_.node).toVector match {
        case Vector(user)
            if !Node.within(nodes, user, member.node) && !Node.within(nodes, member.node, user) &&
              nodes.get(user).exists(node => !node.test) &&
              member.opaque.forall(owner => Node.within(nodes, user, owner)) &&
              !closesCycle(member, user) &&
              !Node.root(nodes, member.node).exists(root => Node.root(nodes, user).exists(versioned(root, _))) =>
          Some(member -> user)
        case _ => None
      }
    }
    def named(member: Member, user: String) = user -> Finding.simple(member.name.takeWhile(_ != '('))
    val owners = moves.groupMap(named(_, _))((member, _) => member.node).view.mapValues(_.distinct.size).toMap
    moves.filter((member, user) => owners(named(member, user)) == 1).flatMap((member, user) =>
      at(
        nodes,
        member,
        Finding.Rule.MisplacedMember,
        s"${member.short} is used only by ${Finding.simple(user)}; move it there"
      ).filterNot(_.suppressedBy(member.suppressed)).map(finding =>
        Moves.Offered(finding, Some(Moves.Move.Relocate(member.name, member.node, member.lines, user)))
      )
    )
  }

  private def drifting(member: Member): Boolean =
    member.unlisted && member.public && !member.test && !member.inherited && member.users.isEmpty

  private def drifted(members: Vector[Member], nodes: Map[String, Node], live: String => Boolean): Vector[Finding] =
    members.view.filter(member => drifting(member) && live(member.node)).flatMap(member =>
      at(
        nodes,
        member,
        Finding.Rule.RegistryDrift,
        s"${member.short} is of the kind the collections of its siblings register, but none lists it; add it to one, " +
          "or derive the registry from the definitions"
      ).filterNot(_.suppressedBy(member.suppressed))
    ).toVector

  // A name is part of the API: renaming the type renames an anonymous given, so this is information, not a warning.
  private def anonymous(givens: Vector[Given], nodes: Map[String, Node], live: String => Boolean): Vector[Finding] =
    givens.view.filter(instance => !instance.named && live(instance.node)).flatMap(instance =>
      Finding.at(
        nodes,
        instance.node,
        Finding.Rule.AnonymousGiven,
        s"${Finding.short(instance.name)} is never referenced by name; it can be anonymous",
        Finding.Level.Info
      ).filterNot(_.suppressedBy(instance.suppressed))
    ).toVector

  // The innermost type, from `scope` outwards, that holds every user.
  @annotation.tailrec
  private def enclosure(nodes: Map[String, Node], scope: Option[String], users: Set[String]): Option[String] =
    scope match {
      case Some(candidate) if !users.forall(Node.within(nodes, _, candidate)) =>
        enclosure(nodes, nodes.get(candidate).flatMap(_.outer), users)
      case other => other
    }

  // Unreferenced nested types are covered by the type-level liveness findings.
  private def hidden(nested: Vector[Nested], nodes: Map[String, Node], live: String => Boolean): Vector[Finding] =
    nested.view.filter(inner => !inner.exposed && inner.users.nonEmpty && live(inner.node)).flatMap { inner =>
      nodes.get(inner.node).filterNot(node => node.test || node.exported).flatMap { _ =>
        enclosure(nodes, Some(inner.outer), inner.users).flatMap { scope =>
          val name   = Finding.simple(scope)
          val access = if (scope == inner.outer) "private" else s"private[$name]"
          Finding.at(
            nodes,
            inner.node,
            Finding.Rule.WeakerAccess,
            s"${Finding.simple(inner.outer)}.${Finding.simple(inner.node)} is referenced only inside $name; " +
              s"it can be $access",
            Finding.Level.Info
          )
        }
      }
    }.toVector
}
