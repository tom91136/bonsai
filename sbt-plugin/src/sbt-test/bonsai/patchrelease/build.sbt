ThisBuild / scalaVersion := "3.10.1"
ThisBuild / bonsaiMode   := BonsaiMode.Relaxed

lazy val checkForwarded = taskKey[Unit]("Check the compile reported the call the library forwards to")

checkForwarded := Def.uncached {
  val analysis = (Compile / compile).value.asInstanceOf[sbt.internal.inc.Analysis]
  val messages = analysis.infos.allInfos.values.toSeq.flatMap(_.getReportedProblems.toSeq.map(_.message))
  assert(messages.exists(_.endsWith("[bonsai:forwarded-static]")), messages.mkString("\n"))
}
