ThisBuild / scalaVersion := "3.10.0"
ThisBuild / bonsaiMode   := BonsaiMode.Relaxed

lazy val checkStrictCounts = inputKey[Unit]("Check how many findings strict mode would fail on, for a tool")

checkStrictCounts := {
  val Seq(tool, expected) = Def.spaceDelimited().parsed
  val counts              = bonsaiStrictCounts.value
  assert(counts.get(tool).contains(expected.toInt), s"strict mode counts $counts, not $expected for $tool")
}
