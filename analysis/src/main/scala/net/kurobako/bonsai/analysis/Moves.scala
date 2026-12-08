package net.kurobako.bonsai.analysis

// The placements the rules of types and members offer, and what a later round says it follows from.
private[analysis] object Moves {

  // A placement a rule offers: a type nested in a host, or a member of `owner` moved to another type.
  enum Move {
    case Nest(node: String, host: String, takes: Boolean = true)
    case Relocate(name: String, owner: String, lines: Int, to: String)

    /** The nodes whose placement this move changes, which a later finding at one of them follows from. */
    def touched: Set[String] = this match {
      case Nest(node, host, _)       => Set(node, host)
      case Relocate(_, owner, _, to) => Set(owner, to)
    }

    /** What a finding of a later round says it follows from. */
    def follows: String = this match {
      case Nest(node, host, _)      => s"this follows once ${Finding.simple(node)} is nested in ${Finding.simple(host)}"
      case Relocate(name, _, _, to) => s"this follows once ${Finding.short(name)} is moved to ${Finding.simple(to)}"
    }
  }

  /** A finding of a round, with the move following it would make. */
  case class Offered(finding: Finding, move: Option[Move])
}
