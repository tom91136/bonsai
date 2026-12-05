package net.kurobako.bonsai.analysis

import scala.collection.MapView

private[analysis] object Maps {

  /** The entries of `left` with those of `right` added, combined where both hold a key. */
  def join[K, V](left: Map[K, V], right: Map[K, V])(combine: (V, V) => V): Map[K, V] =
    right.foldLeft(left)((joined, entry) =>
      joined.updated(entry._1, joined.get(entry._1).fold(entry._2)(combine(_, entry._2)))
    )

  /** The entries with each group of values held as a `Vector`. */
  def frozen[K, V](entries: MapView[K, Iterable[V]]): Map[K, Vector[V]] = entries.mapValues(_.toVector).toMap
}
