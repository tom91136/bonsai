package net.kurobako.bonsai.plugin

/** Compiles a source with the plugin and returns what it reports. */
object Warnings {

  /** The messages of the warnings, each ending in the id of the check that reported it. */
  def of(source: String, options: String*): List[String] = positioned(source, options*).map(_._1)

  /** The lines, counting from 1, of the warnings of one check, sorted. */
  def lines(source: String, check: String): List[Int] =
    positioned(source).collect { case (message, line) if message.endsWith(s"[bonsai:$check]") => line }.sorted

  private def positioned(source: String, options: String*): List[(String, Int)] =
    Compilations.run(Seq(Compilations.Source("Lints.scala", source)), options) { (result, _) =>
      val errors = result.allErrors.map(_.message).toList
      assertNoErrors(errors)
      result.allWarnings.map(warning => (warning.message, warning.pos.line + 1)).toList
    }

  private def assertNoErrors(errors: List[String]): Unit =
    if (errors.nonEmpty) throw AssertionError(errors.mkString("\n"))

  /** The reports of one check, sorted, without anything after the first semicolon. */
  def tagged(found: List[String], check: String): List[String] =
    found.collect { case message if message.endsWith(s"[bonsai:$check]") => message.takeWhile(_ != ';') }.sorted
}
