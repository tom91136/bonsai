package net.kurobako.bonsai.analysis

import scala.collection.mutable

object Graph {

  // The roots with everything `next` leads to from them, directly or not.
  private[analysis] def reachable(next: String => Iterable[String], roots: Set[String]): Set[String] = {
    val visited = mutable.Set.from(roots)
    val pending = mutable.Queue.from(roots)
    while (pending.nonEmpty)
      next(pending.dequeue()).foreach(target => if (visited.add(target)) pending.enqueue(target))
    visited.toSet
  }

  // Whether merging the nodes `from` and `to` of `files` closes a cycle: a path of two or more edges already joins
  // them through another node, in either direction. A single edge between them becomes a self-reference.
  private[analysis] def closesCycle(files: Map[String, Set[String]], from: String, to: String): Boolean = {
    def rejoins(start: String, end: String): Boolean =
      files.getOrElse(start, Set.empty).exists(next =>
        next != end && reachable(files.getOrElse(_, Set.empty), Set(next))(end)
      )
    from != to && (rejoins(from, to) || rejoins(to, from))
  }
}

/** The nodes of a build, the references between them, and the types the program is entered at from outside it.
  *
  * `declared` holds the references outside any method: the signatures, parents, imports and class bodies of a node.
  * `bodies` holds those inside a method the program runs as such, by the method, so that a reference from a method no
  * root reaches can be told apart; `edges` is every reference of either kind.
  *
  * `inlines` holds the uses that expand each inline method, by its key, and `splices` the methods the splices of each
  * inline method call. An inline method is live when a live use expands it, and then its splices are roots. `arguments`
  * holds the types of the build that the type arguments of each such expansion name, with the use that expands it;
  * those types are read by reflection when the method expands a splice. `framework` holds the methods a framework
  * outside the build calls because of their annotations.
  */
case class Graph(
    nodes: Map[String, Node],
    declared: Map[String, Set[String]],
    roots: Set[Root],
    bodies: Map[Use, Set[String]] = Map.empty,
    inlines: Map[String, Set[Use]] = Map.empty,
    splices: Map[String, Set[Use]] = Map.empty,
    arguments: Map[String, Set[(Use, String)]] = Map.empty,
    framework: Set[Use] = Set.empty
) {

  /** The inline methods that expand a splice, directly or through the inline methods they expand. */
  lazy val macros: Set[String] = {
    @annotation.tailrec
    def settle(found: Set[String]): Set[String] = {
      val next = found ++ found.flatMap(inlines.getOrElse(_, Set.empty).flatMap(_.method).filter(inlines.contains(_)))
      if (next == found) found else settle(next)
    }
    settle(splices.collect { case (key, targets) if targets.nonEmpty => key }.toSet)
  }

  lazy val edges: Map[String, Set[String]] = Maps.join(declared, bodies.groupMapReduce(_._1.node)(_._2)(_ ++ _))(_ ++ _)

  /** The references from one top-level type or definition to another, as pairs of the user and what it uses. */
  lazy val units: Vector[(String, String)] =
    edges.toVector
      .flatMap((from, targets) => targets.map(target => Node.outermost(nodes, from) -> Node.outermost(nodes, target)))
      .distinct
      .filter((from, to) => from != to)

  /** The names of the types that are roots, whatever their kind. */
  lazy val rooted: Set[String] = roots.map(_.name)
}
