ThisBuild / scalaVersion := "3.9.0"

lazy val checkChecked = taskKey[Unit]("Check the refinement types the configuration names reach the compiler plugin")

lazy val checkNesting = taskKey[Unit]("Check the limits of the nesting rule the configuration names")

lazy val checkGeneratedDisabled = taskKey[Unit]("Check the rules the configuration disables over generated code")

lazy val checkGeneratedDefault = taskKey[Unit]("Check that no rule is disabled over generated code by default")

lazy val checkCurrent = taskKey[Unit]("Check that the last run did not warn about the configuration file")

lazy val checkStale = taskKey[Unit]("Check that the last run warned that the configuration file changed")

def warned(base: File): Boolean =
  (base ** "out").get().filter(_.getPath.contains("/bonsaiWarnStale/")).exists(log =>
    IO.read(log).contains(".bonsai.conf changed after the build loaded it; run `reload`")
  )

lazy val app = project.in(file(".")).settings(
  checkCurrent := Def.uncached {
    val base = baseDirectory.value
    assert(!warned(base), "warned about an unchanged file")
  },
  checkStale := Def.uncached {
    val base = baseDirectory.value
    assert(warned(base), "did not warn about a changed file")
  },
  checkGeneratedDefault := Def.uncached {
    val disabled = bonsaiGeneratedDisabled.value
    assert(disabled.isEmpty, disabled.toString)
    val options = (Compile / scalacOptions).value
    assert(!options.exists(_.startsWith("-P:bonsai:generated-disable")), options.mkString(" "))
  },
  checkNesting := Def.uncached {
    val limits = bonsaiNesting.value
    assert(limits == Map("depth" -> 3, "size" -> 120), limits.toString)
  },
  checkGeneratedDisabled := Def.uncached {
    val disabled = bonsaiGeneratedDisabled.value
    assert(disabled == Set("duplicate-code", "*"), disabled.toString)
    val options = (Compile / scalacOptions).value
    assert(options.contains("-P:bonsai:generated-disable=*"), options.mkString(" "))
  },
  checkChecked := Def.uncached {
    val options = (Compile / scalacOptions).value
    assert(options.contains("-P:bonsai:checked=demo.where"), options.mkString(" "))
  }
)
