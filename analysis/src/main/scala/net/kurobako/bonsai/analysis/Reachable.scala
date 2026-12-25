package net.kurobako.bonsai.analysis

import scala.annotation.tailrec

private object Reachable {

  /** `start` and all that `next` leads to from it, each visited once. */
  def from[A](start: Iterable[A])(next: A => Iterable[A]): Set[A] = {
    @tailrec def go(pending: List[A], seen: Set[A]): Set[A] = pending match {
      case Nil                        => seen
      case head :: rest if seen(head) => go(rest, seen)
      case head :: rest               => go(next(head).foldLeft(rest)((rest, found) => found :: rest), seen + head)
    }
    go(start.toList, Set.empty)
  }
}
