ThisBuild / scalaVersion := "3.10.0"
ThisBuild / bonsaiMode   := BonsaiMode.Relaxed

lazy val checkStrictCounts = inputKey[Unit]("Check how many findings strict mode would fail on, for a tool")

checkStrictCounts := {
  val Seq(tool, expected) = Def.spaceDelimited().parsed
  val counts              = bonsaiStrictCounts.value
  assert(counts.get(tool).contains(expected.toInt), s"strict mode counts $counts, not $expected for $tool")
}

// Checks the listing of the stored findings that the last check did not report, which it logs.
lazy val checkStoredFindings = inputKey[Unit]("Check the stored findings the last check did not report")

checkStoredFindings := {
  val words = Def.spaceDelimited().parsed
  val lines = bonsaiStoredFindings.value
  val text  = lines.mkString("\n")
  words.foreach(word => assert(text.contains(word), s"the listing does not contain $word:\n$text"))
}

lazy val checkStoredFindingsEmpty = taskKey[Unit]("Check that the last check reported every stored finding")

checkStoredFindingsEmpty := {
  val lines = bonsaiStoredFindings.value
  assert(lines.isEmpty, s"the listing is not empty:\n${lines.mkString("\n")}")
}

// Checks the level a word was logged at, through the log the session keeps.
lazy val checkLoggedLevel = inputKey[Unit]("Check the level a word was logged at")

checkLoggedLevel := {
  val Seq(level, word) = Def.spaceDelimited().parsed
  val file             = state.value.globalLogging.backing.file
  // The debug log echoes the commands themselves, which name the word without being its output.
  val plain            = IO.read(file).replaceAll("\\x1B\\[[0-9;]*m", "")
  val lines            = plain.split('\n').toList.filter(_.contains(word)).filterNot(_.contains("[debug]"))
  assert(lines.nonEmpty, s"the log does not hold $word")
  lines.foreach { line =>
    val label = """\[([a-z]+)\]""".r.findFirstMatchIn(line).map(_.group(1))
    assert(label.contains(level), s"$word was logged as: $line")
  }
}
