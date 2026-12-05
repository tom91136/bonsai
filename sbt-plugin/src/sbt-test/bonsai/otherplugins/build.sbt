ThisBuild / scalaVersion := "3.10.0"
ThisBuild / bonsaiMode   := BonsaiMode.Relaxed

lazy val held = inputKey[Unit]("Check the compiler options hold an option starting with each argument")

lazy val root = project.in(file(".")).settings(
  held := {
    val options = (Compile / compile / scalacOptions).value
    val wanted  = Def.spaceDelimited().parsed
    assert(wanted.forall(prefix => options.exists(_.startsWith(prefix))), options.mkString(" "))
  }
)
