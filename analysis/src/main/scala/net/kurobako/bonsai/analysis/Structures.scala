package net.kurobako.bonsai.analysis

/** How the build's code is arranged: names that repeat their owner or point at what no longer exists, families of
  * aliases, packages and objects that hold two designs, classes and types that stand apart from the one they serve, and
  * dispatch on an enum kept away from it.
  */
object Structures {

  /** A field of `owner` named like it, with the number of places code reads it off a value named the same. */
  case class Stutter(owner: String, node: String, field: String, accesses: Int)

  /** A string literal naming `member` of build types called `owner`, none of which has it. */
  case class Mention(text: String, owner: String, member: String, node: String, test: Boolean)

  /** An alias that fills `constructor` with literal arguments. */
  case class Applied(name: String, node: String, scope: String, constructor: String)

  /** A class or object of the build with the build classes it extends; `unconstructed` when it is a concrete class
    * nothing constructs but through a subclass.
    */
  case class Concrete(name: String, node: String, unconstructed: Boolean, parents: Vector[String])

  /** A member of an object, or a method of a class, with the other members of its owner its body names and the build
    * types it uses.
    */
  case class Member(name: String, owner: String, node: String, siblings: Set[String], types: Set[String])

  /** The data of an enum whose every case a dispatch maps to its own implementation of `parent`: the constructor
    * parameters of the enum and the values the implementations declare, which carry the facts of one case apart.
    */
  case class Split(parent: String, implementations: Vector[String], enumFacts: Vector[String], facts: Vector[String])

  /** A method whose result is a match on its enum `parameter`, naming `covered` of the enum's `cases`; `nearby` when it
    * is in the enum's companion or file. `split` is set when each case maps to its own implementation of one trait.
    */
  case class Dispatch(
      method: String,
      owner: String,
      node: String,
      enumeration: String,
      parameter: String,
      covered: Int,
      cases: Int,
      nearby: Boolean,
      split: Option[Split]
  )

  /** A build type named by the visible signature of a member of `owner`, or by the parents of `owner`. */
  case class Signature(owner: String, named: String, result: Boolean)

  object Model {
    val empty: Model =
      Model(
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Map.empty,
        Counterparts.Model.empty,
        Vector.empty,
        Vector.empty,
        Set.empty,
        Map.empty,
        Vector.empty
      )
  }

  /** `extents` holds the lines of each top-level type; `texts` the strings that are SQL, with the node holding each, an
    * interpolated string counting as its literal parts. `constructions` maps each type constructed by code of the build
    * to the types that construct it; `vocabulary` holds the types that declare only data definitions, which most
    * signatures name without owning anything; `cases` maps a type that is a case of an enum or sealed type to those
    * types.
    */
  case class Model(
      stutters: Vector[Stutter],
      mentions: Vector[Mention],
      applied: Vector[Applied],
      concretes: Vector[Concrete],
      members: Vector[Member],
      classMembers: Vector[Member],
      dispatches: Vector[Dispatch],
      extents: Map[String, Int],
      counterparts: Counterparts.Model,
      bypasses: Vector[Wrappers.Bypass],
      signatures: Vector[Signature],
      traits: Set[String] = Set.empty,
      implementations: Map[String, Set[String]] = Map.empty,
      texts: Vector[(String, String)] = Vector.empty,
      constructions: Map[String, Set[String]] = Map.empty,
      vocabulary: Set[String] = Set.empty,
      cases: Map[String, Set[String]] = Map.empty
  ) {

    /** The model without what it records of the types `named`, which another declaration of the name stands for. */
    def excluding(named: String => Boolean): Model = Model(
      stutters.filterNot(found => named(found.node)),
      mentions.filterNot(found => named(found.node)),
      applied.filterNot(found => named(found.node)),
      concretes.filterNot(found => named(found.node)),
      members.filterNot(found => named(found.node)),
      classMembers.filterNot(found => named(found.node)),
      dispatches.filterNot(found => named(found.node)),
      extents.filterNot((key, _) => named(key)),
      counterparts.excluding(named),
      bypasses.filterNot(found => named(found.node)),
      signatures.filterNot(found => named(found.owner)),
      traits.filterNot(named(_)),
      implementations.collect { case (impl, parents) if !named(impl) => impl -> parents.filterNot(named(_)) }
        .filter(_._2.nonEmpty),
      texts.filterNot((_, node) => named(node)),
      constructions.filterNot((key, _) => named(key)).view.mapValues(_.filterNot(named(_))).filter(_._2.nonEmpty).toMap,
      vocabulary.filterNot(named(_)),
      cases.filterNot((key, _) => named(key)).view.mapValues(_.filterNot(named(_))).filter(_._2.nonEmpty).toMap
    )

    def joined(other: Model): Model = Model(
      stutters ++ other.stutters,
      mentions ++ other.mentions,
      applied ++ other.applied,
      concretes ++ other.concretes,
      members ++ other.members,
      classMembers ++ other.classMembers,
      dispatches ++ other.dispatches,
      extents ++ other.extents,
      counterparts.joined(other.counterparts),
      bypasses ++ other.bypasses,
      signatures ++ other.signatures,
      traits ++ other.traits,
      Maps.join(implementations, other.implementations)(_ ++ _),
      texts ++ other.texts,
      Maps.join(constructions, other.constructions)(_ ++ _),
      vocabulary ++ other.vocabulary,
      Maps.join(cases, other.cases)(_ ++ _)
    )
  }

  private val MinimumFamily     = 3
  private val MinimumSide       = 3
  private val MinimumGroup      = 2
  private val MinimumClassGroup = 4
  private val Tiny              = 10
  private val Small             = 60
  private val Tied              = 120
  private val Callers           = 3
  private val Takes             = 2
  private val Launchers         = Set("main", "run")
  private val Shown             = 4

  def findings(model: Model, graph: Graph): Vector[Finding] = {
    val nodes = graph.nodes
    stutters(model.stutters, nodes) ++ stale(model.mentions, nodes) ++ families(model.applied, nodes) ++
      packages(graph) ++ bases(model.concretes, nodes) ++ disjoint(model.members, Objects, nodes) ++
      disjoint(model.classMembers, Classes, nodes) ++
      dispatches(model.dispatches, nodes) ++
      Counterparts.findings(model.counterparts, nodes) ++ Wrappers.findings(model.bypasses, nodes)
  }

  private def stutters(stutters: Vector[Stutter], nodes: Map[String, Node]): Vector[Finding] = stutters.flatMap {
    stutter =>
      val read = if (stutter.accesses > 0) s", as ${Finding.counted(stutter.accesses, "place")} do" else ""
      Finding.at(
        nodes,
        stutter.node,
        Finding.Rule.FieldStutter,
        s"${Finding.simple(stutter.owner)}.${stutter.field} is named like ${Finding.simple(stutter.owner)}, so code reads " +
          s"${stutter.field}.${stutter.field}$read; name it for what it holds, or give ${Finding.simple(stutter.owner)} the " +
          "operations on it",
        // Until code reads the field off a value named for its type, the name only risks the stutter.
        if (stutter.accesses > 0) Finding.Level.Warning else Finding.Level.Info
      )
  }

  // Strings naming a member of a build type that has no such member, as a rename leaves behind.
  private def stale(mentions: Vector[Mention], nodes: Map[String, Node]): Vector[Finding] =
    mentions.distinct.flatMap(mention =>
      Finding.at(
        nodes,
        mention.node,
        Finding.Rule.StaleNameString,
        s"\"${mention.text}\" names ${mention.owner}.${mention.member}, which no ${mention.owner} of the build has; " +
          "update the string to the name it stands for",
        if (mention.test) Finding.Level.Info else Finding.Level.Warning
      )
    )

  private def families(applied: Vector[Applied], nodes: Map[String, Node]): Vector[Finding] =
    applied.groupBy(alias => (alias.scope, alias.constructor)).toVector.sortBy(_._1).flatMap {
      case ((_, constructor), aliases) =>
        Option.when(aliases.size >= MinimumFamily)(aliases).flatMap(family =>
          Finding.at(
            nodes,
            family.head.node,
            Finding.Rule.ParameterAliasFamily,
            s"${family.size} aliases fill ${Finding.simple(constructor)} with a literal " +
              s"(${Finding.listed(family.map(alias => Finding.simple(alias.name)).sorted, Shown)}), giving each type a second " +
              s"spelling; write ${Finding.simple(constructor)}[...] where they are used",
            Finding.Level.Info
          )
        )
    }

  // Packages whose files fall into two groups of which only one depends on the other, at the split crossed least. A
  // group holding an entry point or a type others name, which a package change would break, is not offered a move.
  private def packages(graph: Graph): Vector[Finding] = {
    val nodes          = graph.nodes
    val files          = nodes.values.filterNot(node => node.test || node.native).groupBy(node => pkg(node.name, nodes))
    val edgesByPackage = graph.edges.toVector.flatMap { (from, targets) =>
      nodes.get(from).collect { case node if !node.test => pkg(node.name, nodes) -> (from -> targets) }
    }.groupMap(_._1)(_._2)
    files.toVector.sortBy(_._1).flatMap { (pkg, members) =>
      val file     = members.map(node => node.name -> node.source).toMap
      val sources  = file.values.toSet
      val named    = members.collect { case node if graph.rooted(node.name) => node.source }.toSet
      val weighted = edgesByPackage.getOrElse(pkg, Vector.empty).flatMap { (from, targets) =>
        file.get(from).toVector.flatMap(source =>
          targets.flatMap(to => file.get(to).collect { case target if source != target => (source, target) })
        )
      }.groupMapReduce(identity)(_ => 1)(_ + _)
      val dependents = weighted.keys.groupMap(_._2)(_._1)
      // The files that depend on a file, directly or not, form a group nothing outside it depends on.
      val uppers = sources.toVector.sorted.map(start => Graph.reachable(dependents.getOrElse(_, Nil), Set(start)))
      val splits = uppers.distinct.flatMap { group =>
        val rest     = sources -- group
        val crossing = weighted.collect { case ((from, to), count) if group(from) && rest(to) => count }.sum
        val internal = weighted.collect {
          case ((from, to), count) if group(from) == group(to) => count
        }.sum
        Option.when(
          group.size >= MinimumSide && rest.size >= MinimumSide && crossing > 0 && crossing * 4 <= internal &&
            !group.exists(named)
        )((group, rest, crossing))
      }
      splits.minByOption((_, _, crossing) => crossing).flatMap { (group, rest, crossing) =>
        Finding.at(
          nodes,
          members.collect { case node if group(node.source) => node.name }.min,
          Finding.Rule.PackageSplitCandidate,
          s"in $pkg, ${group.size} files (${Finding.listed(group.toVector.map(base(_)).sorted, Shown)}) depend on " +
            s"${rest.size} others through ${Finding.counted(crossing, "reference")}, which never depend back; give them a subpackage"
        )
      }
    }
  }

  private def pkg(name: String, nodes: Map[String, Node]): String =
    Node.outermost(nodes, name).split('.').init.mkString(".")

  private def bases(concretes: Vector[Concrete], nodes: Map[String, Node]): Vector[Finding] = {
    val subclasses        = concretes.flatMap(concrete => concrete.parents.map(_ -> concrete)).groupMap(_._1)(_._2)
    def test(key: String) = nodes.get(key).isTest
    concretes.view.filter(_.unconstructed).flatMap { concrete =>
      subclasses.getOrElse(concrete.name, Vector.empty) match {
        // A test double extends what main code constructs elsewhere.
        case Vector(only) if test(only.node) == test(concrete.node) && !nodes.get(concrete.node).exists(_.exported) =>
          val name = Finding.simple(concrete.name)
          Finding.at(
            nodes,
            concrete.node,
            Finding.Rule.BaseClassSingleSubclass,
            if (only.name == concrete.name)
              s"$name is never constructed itself and only its companion object extends it; " +
                "move its members into the object and drop the class"
            else
              s"$name is never constructed itself and only ${Finding.simple(only.name)} extends it; merge them, " +
                s"or give $name a parameter for what ${Finding.simple(only.name)} adds"
          )
        case _ => None
      }
    }.toVector
  }

  private case class Owners(rule: Finding.Rule, minimum: Int, shared: Boolean, kind: String, parts: String)

  private val Objects =
    Owners(Finding.Rule.DisjointObject, MinimumGroup, shared = false, "object", "members that never use each other")
  private val Classes =
    Owners(Finding.Rule.DisjointClass, MinimumClassGroup, shared = true, "class", "methods that never call each other")

  // Owners whose members fall into groups that never name each other and use different types.
  private def disjoint(members: Vector[Member], owners: Owners, nodes: Map[String, Node]): Vector[Finding] =
    members.groupBy(_.owner).toVector.sortBy(_._1).flatMap { (_, declared) =>
      partitions(declared, owners.minimum, owners.shared).flatMap { (head, groups) =>
        Finding.at(
          nodes,
          head.node,
          owners.rule,
          s"${owners.kind} ${Finding.simple(head.owner)} holds ${groups.size} groups of ${owners.parts} and " +
            s"use different types (${summary(groups)}); split it, or move each group next to what it uses",
          Finding.Level.Info
        )
      }
    }

  // The groups `declared` falls into when at least two hold `minimum` members and no two use a common type. Methods
  // that share a type are one group when `shared` is set, as a class's methods over one row type are.
  private def partitions(
      declared: Vector[Member],
      minimum: Int,
      shared: Boolean
  ): Option[(Member, Vector[(Vector[String], Set[String])])] = {
    val names = declared.map(_.name).toSet
    val links =
      declared.flatMap(member => member.siblings.collect { case sibling if names(sibling) => member.name -> sibling })
    val sharing =
      if (!shared) Vector.empty
      else
        declared
          .flatMap(member => member.types.toVector.map(used => member.name -> used))
          .groupMap(_._2)(_._1)
          .values
          .flatMap(members =>
            members.combinations(2).flatMap {
              case Vector(left, right) => Vector(left -> right, right -> left)
              case _                   => Vector.empty
            }
          )
    val adjacent  = (links ++ links.map(_.swap) ++ sharing).groupMap(_._1)(_._2)
    val component = names.toVector.sorted.foldLeft(Map.empty[String, Set[String]]) { (found, name) =>
      if (found.contains(name)) found
      else {
        val connected = Graph.reachable(adjacent.getOrElse(_, Vector.empty), Set(name))
        found ++ connected.map(_ -> connected)
      }
    }
    val groups = declared.groupBy(member => component(member.name)).values.toVector.map { group =>
      (group.map(_.name).distinct.sorted, group.flatMap(_.types).toSet)
    }.filter((found, types) => found.size >= minimum && types.nonEmpty).sortBy(_._1.head)
    val separate = groups.size >= 2 && groups.combinations(2).forall {
      case Vector((_, left), (_, right)) => (left & right).isEmpty
      case _                             => true
    }
    Option.when(separate)(declared.head -> groups)
  }

  private def summary(groups: Vector[(Vector[String], Set[String])]): String =
    groups.map((names, _) => names.take(Shown).mkString("{", ", ", "}")).mkString(", ")

  private case class Candidate(
      node: String,
      why: String,
      host: Option[String],
      entry: Boolean,
      safe: Vector[String] = Vector.empty
  )

  // Top-level types alone in their file that few other types use, and entry points that only run one type, with the
  // type each belongs in. A type whose results and parents are nested types of one other goes there, whoever calls it;
  // so does one that only that other names in a signature, up to twice the size a lone user is given. Failing both, a
  // small type one type uses goes to it, and a tiny one two types use has no host to name. A host takes at most two,
  // counting what is nested in it already and what earlier rounds offered it. A home whose nesting would close a file
  // cycle is not offered.
  private[analysis] def satellites(
      model: Model,
      graph: Graph,
      taken: Map[String, Int],
      nested: Map[String, Int]
  ): Vector[Moves.Offered] = {
    val nodes                   = graph.nodes
    def production(key: String) = nodes.get(key).isProduction
    val links                   = graph.units.filter((from, to) => production(from) && production(to))
    val linked                  = links.toSet
    val users                   = links.groupMap(_._2)(_._1).view.mapValues(_.distinct).toMap
    val uses                    = links.groupMap(_._1)(_._2).view.mapValues(_.distinct).toMap
    lazy val files              = Smells.fileEdges(nodes, graph.edges)
    // Nesting into the host merges the two files, which closes a cycle when a path already joins them.
    def closesCycle(node: String, host: String): Boolean =
      (nodes.get(node), nodes.get(host)) match {
        case (Some(from), Some(to)) => Graph.closesCycle(files, from.source, to.source)
        case _                      => false
      }
    val named = model.signatures.flatMap(signature =>
      nodes.get(signature.named).map(node =>
        (
          Node.outermost(nodes, signature.owner),
          Node.outermost(nodes, signature.named),
          node.outer.nonEmpty,
          signature.result
        )
      )
    ).filter((owner, to, _, _) => linked(owner -> to))
    // A type that builds or extends the nested types of another is a part of it; one that takes them as parameters
    // only configures itself with them.
    val building  = named.collect { case (owner, to, true, true) => owner -> to }.groupMap(_._1)(_._2)
    val naming    = named.collect { case (owner, to, false, _) => to -> owner }.groupMap(_._1)(_._2)
    val returning =
      named.collect { case (owner, to, false, true) if model.traits(owner) => to -> owner }.groupMap(_._1)(_._2)
    val launchers = model.members.groupMap(_.owner)(_.name).collect {
      case (owner, names) if names.contains("main") && names.forall(Launchers) => owner
    }.toSet
    def sole(candidates: Iterable[String]): Option[String] = candidates.toVector.distinct match {
      case Vector(only) => Some(only)
      case _            => None
    }
    def collapse(target: String, candidates: Vector[String]): Vector[String] = {
      val present = candidates.toSet
      candidates.filterNot(candidate =>
        model.implementations.getOrElse(candidate, Set.empty).exists(parent => parent != target && present(parent))
      )
    }
    // A type that declares only data owns nothing, so it is no home: the type that builds the satellite is.
    def owner(node: Node)(host: String, why: String): Option[(String, String)] =
      if (model.vocabulary(host)) {
        val builders =
          model.constructions.getOrElse(
            node.name,
            Set.empty
          ).filter(key => production(key)).map(Node.outermost(nodes, _)) -
            node.name
        sole(builders).map(builder => builder -> s"built only by ${Finding.simple(builder)}")
      } else Some(host -> why)
    def bound(node: Node): Option[(String, String)] = {
      val hosts      = building.getOrElse(node.name, Vector.empty)
      val signatures =
        sole(hosts).map(host => host -> s"tied to ${Finding.simple(host)} by its signatures").orElse {
          val callers   = collapse(node.name, naming.getOrElse(node.name, Vector.empty))
          val contracts = collapse(node.name, returning.getOrElse(node.name, Vector.empty))
          Option.when(hosts.isEmpty)(
            sole(callers).map(host => host -> s"named in a signature only by ${Finding.simple(host)}").orElse(
              sole(contracts).map(host => host -> s"named in a signature of ${Finding.simple(host)}")
            )
          ).flatten
        }
      signatures.flatMap((host, why) => owner(node)(host, why))
    }
    def hostable(node: Node)(host: String) = nodes(host).module == node.module
    val alone = nodes.values.filter(_.outer.isEmpty).groupBy(_.source).values.view.map(_.toVector).collect {
      case Vector(node) if !node.test && !node.exported && !node.native => node
    }
    val moves = alone.toVector.sortBy(_.name).flatMap { node =>
      val by    = collapse(node.name, users.getOrElse(node.name, Vector.empty))
      val roots = graph.rooted(node.name)
      val entry = roots && launchers(node.name)
      model.extents.get(node.name).flatMap { lines =>
        val size    = s"${Finding.simple(node.name)} is ${Finding.counted(lines, "line")}"
        val hosting = hostable(node)
        val moved   =
          if (entry)
            sole(uses.getOrElse(node.name, Vector.empty))
              .filter(host => hosting(host) && !closesCycle(node.name, host))
              .map(host =>
                Candidate(
                  node.name,
                  s"${Finding.simple(node.name)} is an entry point of ${Finding.counted(lines, "line")} that only runs ${Finding.simple(host)}",
                  Some(host),
                  entry
                )
              )
          else if (roots || by.isEmpty || by.size > Callers) None
          else
            bound(node)
              .filter((host, _) =>
                lines <= Tied && hosting(host) && by != Vector(host) && !closesCycle(node.name, host)
              )
              .map((host, why) => Candidate(node.name, s"$size in a file of its own, $why", Some(host), entry))
              .orElse(by match {
                case Vector(only) if lines <= Small && hosting(only) && !closesCycle(node.name, only) =>
                  Some(
                    Candidate(
                      node.name,
                      s"$size in a file of its own, used only by ${Finding.simple(only)}",
                      Some(only),
                      entry
                    )
                  )
                case Vector(_, _) if lines < Tiny =>
                  val safe = collapse(node.name, users.getOrElse(node.name, Vector.empty)).filterNot(
                    closesCycle(node.name, _)
                  )
                  Option.when(safe.nonEmpty)(
                    Candidate(
                      node.name,
                      s"$size in a file of its own, used only by ${by.map(Finding.simple(_)).sorted.mkString(" and ")}",
                      None,
                      entry,
                      safe
                    )
                  )
                case _ => None
              })
        moved
      }
    }
    // A hint for a type with two users is where it belongs too, so a move that would undo it is resolved like a pair.
    def homed(move: Candidate): Option[String] =
      move.host.orElse(Option.when(move.safe.size == 1 && hostable(nodes(move.node))(move.safe.head))(move.safe.head))
    val yielding =
      looping(moves.flatMap(move => homed(move).map(move.node -> _)).toMap, node => (model.extents(node), node))
    val offered = moves.filterNot(move => yielding(move.node))
    // A host that moves keeps its own finding: the two-user hint names where a type belongs without owning the round.
    val moved   = offered.collect { case Candidate(_, _, Some(host), false, _) => host }.toSet
    val staying = offered.filter(candidate => candidate.entry || !moved(candidate.node))
    // The types each host already holds leave room for fewer of the ones offered, the smaller first and then by name.
    def room(host: String) = Takes - nested.getOrElse(host, 0) - taken.getOrElse(host, 0)
    val (assigned, _)      = staying.view
      .filterNot(_.entry)
      .flatMap(move =>
        move.host
          .orElse(Option.when(move.safe.size == 1 && hostable(nodes(move.node))(move.safe.head))(move.safe.head))
          .map(host => (host, model.extents.getOrElse(move.node, 0), move.node))
      )
      .toVector
      .sorted
      .foldLeft((Map.empty[String, String], Map.empty[String, Int])) { case ((found, counts), (host, _, node)) =>
        val count = counts.getOrElse(host, 0)
        if (count < room(host)) (found.updated(node, host), counts.updated(host, count + 1)) else (found, counts)
      }
    staying.flatMap { move =>
      val host    = if (move.entry) move.host else assigned.get(move.node)
      val placed  = if (move.host.nonEmpty) host else host.filter(host => move.safe.contains(host))
      val finding = Finding.at(
        nodes,
        move.node,
        Finding.Rule.SatelliteType,
        s"${move.why}; nest it in the companion of ${placed.fold("the type it belongs with")(Finding.simple(_))}"
      )
      if (move.host.nonEmpty)
        finding
          .filter(_ => host.nonEmpty)
          .map(found =>
            Moves.Offered(found, host.map(host => Moves.Move.Nest(move.node, host, takes = !move.entry)))
          )
      else finding.map(found => Moves.Offered(found, placed.map(host => Moves.Move.Nest(move.node, host))))
    }
  }

  // The types whose move would close a loop of the moves of one round, `homes` mapping each type to its host: on each
  // loop the largest by `rank` yields.
  private[analysis] def looping(homes: Map[String, String], rank: String => (Int, String)): Set[String] =
    homes.keySet.filter { node =>
      val path = Iterator.iterate(homes.get(node))(_.flatMap(host => homes.get(host))).take(homes.size).flatten.toVector
      path.contains(node) &&
      path.takeWhile(_ != node).forall(other => Ordering[(Int, String)].gt(rank(node), rank(other)))
    }

  // The types each type already holds that only its file uses and that are no case of a sealed type declared in it,
  // which leave room for fewer satellites.
  private[analysis] def nestedTypes(model: Model, graph: Graph): Map[String, Int] = {
    val nodes  = graph.nodes
    val inners = nodes.values.toVector.flatMap(inner => inner.outer.map(_ -> inner))
    val nested = inners.map(_._2.name).toSet
    val users  =
      graph.edges.toVector.flatMap((from, targets) => targets.filter(nested).map(_ -> from)).groupMap(_._1)(_._2)
    inners.collect {
      case (host, inner)
          if users.getOrElse(inner.name, Vector.empty).forall(from =>
            nodes.get(from).exists(_.source == nodes(host).source)
          ) && !model.cases.getOrElse(inner.name, Set.empty).exists(parent => Node.within(nodes, parent, host)) =>
        host
    }.groupMapReduce(identity)(_ => 1)(_ + _)
  }

  // A match naming fewer than half of the cases leaves the rest to a default, which is not a dispatch.
  private def dispatches(dispatches: Vector[Dispatch], nodes: Map[String, Node]): Vector[Finding] =
    dispatches.filter(dispatch => dispatch.nearby && dispatch.covered * 2 >= dispatch.cases).groupBy(dispatch =>
      (dispatch.owner, dispatch.enumeration)
    ).toVector.sortBy(_._1).flatMap { case ((_, enumeration), found) =>
      val level = if (found.size >= 2) Finding.Level.Warning else Finding.Level.Info
      found.flatMap(dispatch =>
        Finding.at(
          nodes,
          dispatch.node,
          Finding.Rule.EnumDispatchFunction,
          s"${Finding.simple(dispatch.method)} matches its ${Finding.simple(enumeration)} parameter ${dispatch.parameter} over its cases; " +
            dispatch.split.fold(
              s"make it a method of ${Finding.simple(enumeration)}, beside the cases it dispatches on"
            )(
              divided(Finding.simple(enumeration), _)
            ),
          level
        )
      )
    }

  private def divided(enumeration: String, split: Split): String = {
    val parent = Finding.simple(split.parent)
    s"each case has its own $parent (${split.implementations.map(Finding.simple(_)).mkString(", ")}), so the facts of " +
      s"each case are split between $enumeration (${split.enumFacts.mkString(", ")}) and the $parent " +
      s"(${split.facts.mkString(", ")}); give them one owner, either the cases of $enumeration implementing $parent " +
      s"or the implementations holding the data of $enumeration"
  }

  private def base(path: String): String = path.split('/').last
}
