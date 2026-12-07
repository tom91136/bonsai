package net.kurobako.bonsai.sbt

import sbt.*
import sbt.Keys.*
import sbt.internal.util.Appender
import sbt.internal.util.MessageOnlyException

private[sbt] object Compat {
  inline def uncached[A](inline a: A): A = Def.uncached(a)

  def capture(appenders: String => Seq[Appender]): Setting[?] =
    extraAppenders := {
      val previous = (Global / extraAppenders).value
      key => previous(key) ++ appenders(Def.displayFull(key))
    }

  def fail(message: String): Nothing = throw MessageOnlyException(message)

  def dependencyPaths: Def.Initialize[Task[Seq[String]]] = Def.task {
    val converter = fileConverter.value
    dependencyClasspath.value.map(entry =>
      converter.toPath(entry.data).toString
    )
  }
}
