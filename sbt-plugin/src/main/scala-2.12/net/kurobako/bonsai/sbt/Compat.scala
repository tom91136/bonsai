package net.kurobako.bonsai.sbt

import sbt._
import sbt.Keys._
import sbt.internal.util.Appender
import sbt.internal.util.MessageOnlyException

private[sbt] object Compat {
  def uncached[A](a: A): A = a

  def capture(appenders: String => Seq[Appender]): Setting[_] =
    extraAppenders := {
      val previous = (Global / extraAppenders).value
      key => previous(key) ++ appenders(Def.displayFull(key))
    }

  def fail(message: String): Nothing = throw new MessageOnlyException(message)

  def dependencyPaths: Def.Initialize[Task[Seq[String]]] = Def.task {
    dependencyClasspath.value.map(_.data.toString)
  }
}
