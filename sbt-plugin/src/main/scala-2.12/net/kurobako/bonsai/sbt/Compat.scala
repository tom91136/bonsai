package net.kurobako.bonsai.sbt

import java.io.ByteArrayOutputStream
import java.io.PrintStream
import java.nio.charset.StandardCharsets.UTF_8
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

  def buffer(): ByteArrayOutputStream = new ByteArrayOutputStream()

  def printing(sink: ByteArrayOutputStream): PrintStream = new PrintStream(sink, true, UTF_8)

  def dependencyPaths: Def.Initialize[Task[Seq[String]]] = Def.task {
    dependencyClasspath.value.map(_.data.toString)
  }
}
