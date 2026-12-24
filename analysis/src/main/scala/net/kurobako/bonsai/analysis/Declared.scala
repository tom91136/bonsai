package net.kurobako.bonsai.analysis

object Declared {

  def findings(rule: Finding.Rule, message: String, declared: Vector[Declared], nodes: Map[String, Node])
      : Vector[Finding] =
    declared.distinctBy(found => (found.file, found.line, found.name)).flatMap(found =>
      nodes.get(found.node).map(node =>
        Finding(rule, node.copy(line = found.line), s"${found.name}: $message", suppressed = found.suppressed)
      )
    )
}

case class Declared(node: String, name: String, file: String, line: Int, suppressed: Set[String])
