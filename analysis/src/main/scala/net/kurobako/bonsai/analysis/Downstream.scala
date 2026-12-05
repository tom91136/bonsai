package net.kurobako.bonsai.analysis

import scala.annotation.tailrec

private[analysis] object Downstream {

  private enum Key {
    case Whole(node: String)
    case Part(node: String, name: String)
  }

  private case class Site(node: String, method: Option[String])

  private case class Candidate(key: Key, owner: Node, sites: Vector[Site], tested: Boolean, line: Int, label: String)

  private def simple(name: String): String = Finding.simple(name.takeWhile(_ != '('))

  private def label(name: String): String = {
    val (path, parameters) = name.span(_ != '(')
    Finding.simple(path) + parameters
  }

  private def joined(names: Vector[String]): String = names match {
    case init :+ last if init.nonEmpty => s"${init.mkString(", ")} and $last"
    case _                             => names.mkString
  }

  /** Top-level types and definitions, and the public members of top-level objects, that production code of one other
    * module reaches, directly or through other candidates that module alone reaches. Each candidate is judged for each
    * module that uses one of the candidates of its own, by dropping any whose users lie outside that module and outside
    * the candidates still standing, and then keeping those that a use from the module reaches. Code outside the build,
    * entry points and generated code keep a unit in its module, and tests are users of no module, so they only move
    * along.
    */
  def findings(structures: Structures.Model, members: Members.Model, graph: Graph): Vector[Finding] = {
    val nodes                         = graph.nodes
    def eligible(node: Node): Boolean =
      node.outer.isEmpty && !node.test && !node.exported && !node.generated && !graph.rooted(node.name)
    def module(site: Site): Option[String] = nodes.get(site.node).map(_.module)
    val users                              = graph.units.groupMap(_._2)(_._1)
    val wholes                             = nodes.values.toVector.filter(eligible(_)).map { node =>
      val (tests, production) = users.getOrElse(node.name, Vector.empty).partition(nodes.get(_).isTest)
      Candidate(Key.Whole(node.name), node, production.map(Site(_, None)), tests.nonEmpty, node.line, simple(node.name))
    }
    val reads = structures.members.groupMapReduce(member => member.node -> member.name)(member =>
      member.siblings -> member.types
    )((left, right) => (left._1 ++ right._1) -> (left._2 ++ right._2))
    val visible = members.members.filter(_.public).map(member => member.node -> simple(member.name)).toSet
    def standalone(member: Members.Member): Boolean = reads.get(member.node -> simple(member.name)).exists {
      (siblings, types) =>
        siblings.forall(sibling => visible(member.node -> sibling)) &&
        !types.exists(named => named != member.node && Node.within(nodes, named, member.node))
    }
    val parts = members.members.filter(member =>
      member.public && !member.test && !member.overriding && !member.inherited && !member.deferred && !member.field &&
        !member.alias && !member.derived && standalone(member)
    ).flatMap(member =>
      nodes.get(member.node).filter(eligible(_)).map { owner =>
        val uses                = member.users ++ member.key.flatMap(key => members.calls.get(key)).getOrElse(Set.empty)
        val (tests, production) = uses.toVector.partition(use => nodes.get(use.node).isTest)
        Candidate(
          Key.Part(member.node, member.name),
          owner,
          production.map(use => Site(use.node, use.method)).distinct,
          tests.nonEmpty,
          member.line,
          label(member.name)
        )
      }
    )
    val candidates = wholes ++ parts
    val keyed      =
      members.members.flatMap(member => member.key.map((member.node, _) -> Key.Part(member.node, member.name))).toMap
    def standing(site: Site): Vector[Key] =
      Key.Whole(Node.outermost(nodes, site.node)) +:
        site.method.flatMap(method => keyed.get(site.node -> method)).toVector

    def judged(owner: String, destination: String, group: Vector[Candidate]): (Set[Key], Set[Key]) = {
      def accepted(alive: Set[Key])(site: Site): Boolean = module(site) match {
        case Some(`destination`) => true
        case Some(`owner`)       => standing(site).exists(alive)
        case _                   => false
      }
      @tailrec
      def settle(alive: Set[Key]): Set[Key] = {
        val next = group.collect { case candidate if candidate.sites.forall(accepted(alive)(_)) => candidate.key }.toSet
        if (next == alive) alive else settle(next)
      }
      val alive = settle(group.map(_.key).toSet)
      @tailrec
      def reach(kept: Set[Key]): Set[Key] = {
        val next = kept ++ group.collect {
          case candidate
              if alive(candidate.key) &&
                candidate.sites.exists(site => module(site).contains(destination) || standing(site).exists(kept)) =>
            candidate.key
        }
        if (next == kept) kept else reach(next)
      }
      alive -> reach(Set.empty)
    }

    val judgements = candidates.groupBy(_.owner.module).toVector.sortBy(_._1).flatMap { (owner, group) =>
      group.flatMap(_.sites).flatMap(module(_)).distinct.filter(_ != owner).sorted.map { destination =>
        destination -> judged(owner, destination, group)
      }
    }
    val moved    = judgements.flatMap((destination, judgement) => judgement._2.toVector.map(_ -> destination)).toMap
    val standsBy = judgements.map((destination, judgement) => destination -> judgement._1).toMap

    def tests(group: Vector[Candidate], plural: Boolean): String =
      if (group.exists(_.tested)) s", with the tests that ${if (plural) "use them" else "use it"}" else ""

    val byOwner = parts.groupBy(_.owner.name)
    wholes.sortBy(_.owner.name).flatMap { whole =>
      val unit = whole.owner
      val own  = byOwner.getOrElse(unit.name, Vector.empty)
      moved.get(whole.key).filter(destination => own.forall(part => standsBy(destination)(part.key))) match {
        case Some(destination) =>
          Finding.at(
            nodes,
            unit.name,
            Finding.Rule.DownstreamOnly,
            s"${whole.label} in ${unit.module} is used in production only by $destination; " +
              s"move it to $destination${tests(whole +: own, plural = false)}",
            Finding.Level.Info
          )
        case None =>
          own.filter(part => moved.contains(part.key)).groupBy(part => moved(part.key)).toVector.sortBy(_._1).flatMap {
            (destination, group) =>
              val ordered = group.sortBy(_.line)
              val several = ordered.size > 1
              Finding.at(
                nodes,
                unit.name,
                Finding.Rule.DownstreamOnly,
                s"${whole.label}.${joined(ordered.map(_.label).distinct)} in ${unit.module} " +
                  s"${if (several) "are" else "is"} used in production only by $destination" +
                  s"${if (several) ", directly or through each other" else ""}; " +
                  s"move ${if (several) "them" else "it"} to $destination${tests(ordered, several)}",
                Finding.Level.Info,
                line = ordered.head.line
              )
          }
      }
    }
  }
}
