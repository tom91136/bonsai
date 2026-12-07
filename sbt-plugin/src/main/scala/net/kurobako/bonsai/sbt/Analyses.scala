package net.kurobako.bonsai.sbt

import sbt.*
import sbt.Keys.*
import sbt.internal.inc.Analysis

private[sbt] object Analyses {
  def compiled: Def.Initialize[Task[(Seq[String], Seq[String])]] = Def.task {
    val converter = fileConverter.value
    val relations = compile.value.asInstanceOf[Analysis].relations
    (
      relations.allSources.toSeq.map(entry => converter.toPath(entry).toString).sorted,
      relations.allProducts.toSeq.map(entry => converter.toPath(entry).toString).sorted
    )
  }

  /** The messages of the warnings the compiler reported for this configuration. */
  def problems: Def.Initialize[Task[Seq[String]]] = Def.task {
    compile.value.asInstanceOf[Analysis].infos.allInfos.values.toSeq.flatMap(_.getReportedProblems.toSeq.map(_.message))
  }
}
