package net.kurobako.bonsai.analysis

// The placement rules of types and members, run in rounds: following a round's remedies changes the model, and the
// next round reports what that exposes.
private object Rounds {

  // The most rounds one run reports; each round nests or moves at least one thing, so the loop ends on its own.
  private val Rounds = 8

  private case class State(structures: Structures.Model, members: Members.Model, graph: Graph)

  /** The placement findings of one run, each round computed from the model the round before it moved. */
  def findings(
      structures: Structures.Model,
      members: Members.Model,
      graph: Graph,
      reach: Reach
  ): Vector[Finding] = {
    val nested = Structures.nestedTypes(structures, graph)
    def round(
        index: Int,
        state: State,
        taken: Map[String, Int],
        causes: Map[String, Moves.Move],
        seen: Set[(rule: Finding.Rule, node: String, detail: String)]
    ): Vector[Finding] =
      if (index > Rounds) Vector.empty
      else {
        val offered =
          Structures.satellites(state.structures, state.graph, taken, nested) ++
            Members.placement(state.members, state.graph, reach)
        val moves = offered.flatMap(_.move)
        val fresh =
          offered.filterNot(found => seen((found.finding.rule, found.finding.node.name, found.finding.detail)))
        // Only a later finding with a remedy of its own is a layer: one that names no move adds nothing to follow.
        val shown = fresh.flatMap { found =>
          if (index == 0) Some(found.finding)
          else
            found.move.map(move => found.finding.copy(detail = s"${found.finding.detail}; ${follows(move, causes)}"))
        }
        if (moves.isEmpty) shown
        else {
          // A type nested in a host explains a member's move there, which is applied but adds no cause of its own.
          val hosts    = moves.collect { case Moves.Move.Nest(node, host, _) => node -> host }.toMap
          val explains = moves.filterNot {
            case Moves.Move.Relocate(_, owner, _, to) => hosts.get(owner).contains(to)
            case _                                    => false
          }
          val next       = apply(moves, state)
          val nextCauses = explains.foldLeft(causes)((found, move) =>
            move.touched.foldLeft(found)((at, node) => at.updated(node, move))
          )
          val nextTaken = moves.foldLeft(taken) {
            case (counts, Moves.Move.Nest(_, host, takes)) if takes =>
              counts.updated(host, counts.getOrElse(host, 0) + 1)
            case (counts, _) => counts
          }
          shown ++ round(
            index + 1,
            next,
            nextTaken,
            nextCauses,
            seen ++ fresh.map(found =>
              (rule = found.finding.rule, node = found.finding.node.name, detail = found.finding.detail)
            )
          )
        }
      }
    round(0, State(structures, members, graph), Map.empty, Map.empty, Set.empty)

  }

  // What a later finding follows from: the earlier move that changed a type its own move touches.
  private[analysis] def follows(move: Moves.Move, causes: Map[String, Moves.Move]): String =
    move.touched.toVector.flatMap(node => causes.get(node)).headOption.fold(Earlier)(_.follows)

  private val Earlier = "this follows once the findings before it are followed"

  // Applies a set of moves to the model and graph, the one function both placement rules follow their findings with.
  private def apply(moves: Vector[Moves.Move], state: State): State =
    moves.foldLeft(state)((current, move) => apply(move, current))

  private def apply(move: Moves.Move, state: State): State = move match {
    case Moves.Move.Nest(node, host, _) =>
      val nodes   = state.graph.nodes
      val extents = state.structures.extents
      state.copy(
        graph = state.graph.copy(nodes =
          nodes.updated(node, nodes(node).copy(outer = Some(host), source = nodes(host).source))
        ),
        structures = state.structures.copy(extents =
          extents.updated(host, extents.getOrElse(host, 0) + extents.getOrElse(node, 0)) - node
        )
      )
    case Moves.Move.Relocate(name, owner, moved, to) =>
      val nodes   = state.graph.nodes
      val from    = Node.outermost(nodes, owner)
      val target  = Node.outermost(nodes, to)
      val extents = state.structures.extents
      state.copy(
        members = state.members.copy(members =
          state.members.members.map(found =>
            if (found.node == owner && found.name == name) found.copy(node = to) else found
          )
        ),
        structures = state.structures.copy(extents =
          extents
            .updated(from, math.max(0, extents.getOrElse(from, 0) - moved))
            .updated(target, extents.getOrElse(target, 0) + moved)
        )
      )
  }
}
