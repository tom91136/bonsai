ThisBuild / scalaVersion := "3.9.0"
ThisBuild / bonsaiMode   := BonsaiMode.Relaxed

lazy val flagged   = inputKey[Unit]("Check the compiler options hold each argument")
lazy val testing   = inputKey[Unit]("Check the compiler options of Test hold each argument")
lazy val undemoted = taskKey[Unit]("Check the compiler options demote none of bonsai's warnings")
lazy val recordClasses = taskKey[Unit]("Record when the classes of the main sources were last written")
lazy val checkClasses  = taskKey[Unit]("Check the classes of the main sources were not written since recorded")

def written(classes: File): Long =
  Path.allSubpaths(classes).collect { case (file, name) if name.endsWith(".class") => file.lastModified }.max

lazy val root = project.in(file(".")).settings(
  scalacOptions := Seq("-feature", "-Werror"),
  flagged := {
    val options = (Compile / scalacOptions).value
    val wanted  = Def.spaceDelimited().parsed
    assert(wanted.forall(options.contains), options.mkString(" "))
  },
  testing := {
    val options = (Test / scalacOptions).value
    val wanted  = Def.spaceDelimited().parsed
    assert(wanted.forall(options.contains), options.mkString(" "))
  },
  undemoted := {
    val options = (Compile / compile / scalacOptions).value
    assert(!options.exists(_.startsWith("-Wconf:msg=\\[bonsai")), options.mkString(" "))
  },
  recordClasses := Def.uncached {
    IO.write(target.value / "classes.stamp", written((Compile / classDirectory).value).toString)
  },
  checkClasses := Def.uncached {
    val recorded = IO.read(target.value / "classes.stamp").toLong
    val now      = written((Compile / classDirectory).value)
    assert(now == recorded, s"classes written at $now, after $recorded")
  }
)
