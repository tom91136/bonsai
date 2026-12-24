package net.kurobako.bonsai.analysis

import java.nio.file.Path

object Node {

  /** Whether `inner` is `outer` or a type declared, at any depth, inside it. */
  @annotation.tailrec
  def within(nodes: collection.Map[String, Node], inner: String, outer: String): Boolean =
    inner == outer ||
      (nodes.get(inner).flatMap(_.outer) match {
        case Some(enclosing) => within(nodes, enclosing, outer)
        case None            => false
      })

  /** The type `key` is declared in, at any depth, or `key` itself when it is declared at the top level. */
  @annotation.tailrec
  def outermost(nodes: collection.Map[String, Node], key: String): String = nodes.get(key).flatMap(_.outer) match {
    case Some(outer) => outermost(nodes, outer)
    case None        => key
  }

  /** The source directory the package of the type `key` starts in, when its file lies where its package says. */
  def root(nodes: collection.Map[String, Node], key: String): Option[Path] = {
    val top = outermost(nodes, key)
    nodes.get(top).flatMap(node => Option(Path.of(node.source).getParent)).flatMap(directory =>
      top.split('.').dropRight(1).foldRight(Option(directory))((name, at) =>
        at.filter(found => Option(found.getFileName).exists(_.toString == name)).flatMap(found =>
          Option(found.getParent)
        )
      )
    )
  }

  extension (node: Option[Node]) {
    def isTest: Boolean       = node.exists(_.test)
    def isProduction: Boolean = node.exists(!_.test)
  }
}

/** A type, with its companion merged in, or a top-level definition; `exported` when code outside the build uses it, as
  * the public API of a library or a type the build names reflectively, and `suppressed` holds the rule ids its
  * suppressing annotations name, with `*` for every rule.
  */
case class Node(
    name: String,
    module: String,
    scope: Output.Scope,
    source: String,
    line: Int,
    generated: Boolean,
    exported: Boolean,
    outer: Option[String],
    suppressed: Set[String] = Set.empty,
    native: Boolean = false
) {
  def test: Boolean = scope == Output.Scope.Test
}
