// Compares a run with the previous one and renders the job summary.

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import scala.jdk.CollectionConverters.*

case class Before(status: String, findings: Vector[String], sbtVersion: Option[String] = None)

val SbtDownloadFailed = "sbt-download-failed"

case class Row(
    output: Output,
    failures: Vector[Failure],
    before: Option[Before],
    missing: Vector[String] = Vector.empty,
    unsupported: Vector[Scala3Module] = Vector.empty,
    setAside: Vector[Failure] = Vector.empty
) {
  def name: String              = output.name
  def fullyUnsupported: Boolean = output.modules.nonEmpty && unsupported.size == output.modules.size
  def regressed: Boolean        = !fullyUnsupported && before.exists(_.status == "ok") && output.status != "ok" &&
    output.status != SbtDownloadFailed && !(output.build.contains(0) && failures.isEmpty && setAside.nonEmpty)
  def red: Boolean = !fullyUnsupported && (failures.nonEmpty || regressed)
}

case class Changes(name: String, added: Vector[String], removed: Vector[String]) {
  def size: Int = added.size + removed.size
}

def failureKinds(row: Row): String = row.failures.map(_.kind).distinct.mkString(", ")

val Statuses = Vector(
  "ok",
  "failed",
  "timeout",
  "oom",
  "killed",
  "clone-failed",
  SbtDownloadFailed,
  "runner-error",
  "not-run",
  "missing"
)

def changes(current: Vector[String], previous: Vector[String]): (Vector[String], Vector[String]) = {
  def counted(lines: Vector[String])                    = lines.groupMapReduce(identity)(_ => 1)(_ + _)
  val after                                             = counted(current)
  val before                                            = counted(previous)
  def surplus(a: Map[String, Int], b: Map[String, Int]) =
    a.toVector.sortBy(_._1).flatMap((line, n) => Vector.fill(n - b.getOrElse(line, 0))(line))
  (surplus(after, before), surplus(before, after))
}

def rows(
    outputs: Iterator[Output],
    previous: Map[String, Before],
    supported: Vector[String] = Vector.empty
): Vector[Row] =
  outputs.map { output =>
    val kept =
      output.copy(log = output.log.takeRight(20), err = output.err.takeRight(20), crash = output.crash.takeRight(20))
    val unsupported    = Scala3.unsupportedModules(output.modules, supported)
    val unsupportedIds = output.manifests.filter(m => m.modules.nonEmpty && m.modules.forall(unsupported.contains))
      .map(_.id).toSet
    val fully                = output.modules.nonEmpty && unsupported.size == output.modules.size
    val (setAside, failures) =
      if (fully) (Health.assess(output), Vector.empty)
      else Health.assess(output).partition(failure => failure.source.exists(unsupportedIds.contains))
    Row(
      kept,
      failures,
      previous.get(output.name),
      Health.missing(output),
      unsupported,
      setAside
    )
  }.toVector

def findingChanges(all: Vector[Row]): Vector[Changes] =
  all.flatMap { row =>
    row.before.map { before =>
      val (added, removed) = changes(row.output.findings, before.findings)
      Changes(row.name, added, removed)
    }
  }.filter(_.size > 0).sortBy(c => (-c.size, c.name))

def readPrevious(dir: Path): Map[String, Before] =
  if (!Files.isDirectory(dir)) Map.empty
  else {
    val stream = Files.list(dir)
    try
      stream.iterator.asScala.filter(Files.isDirectory(_)).flatMap { project =>
        val status   = project.resolve("status")
        val findings = project.resolve("findings")
        val version  = project.resolve("sbt-version")
        Option.when(Files.isRegularFile(status))(
          project.getFileName.toString -> Before(
            Files.readString(status, ISO_8859_1).trim,
            if (Files.isRegularFile(findings)) Files.readAllLines(findings, ISO_8859_1).asScala.toVector
            else Vector.empty,
            Option.when(Files.isRegularFile(version))(Files.readString(version, ISO_8859_1).trim)
          )
        )
      }.toMap
    finally stream.close()
  }

def writeBaseline(outputs: Vector[Output], from: Path, dir: Path, previous: Map[String, Before] = Map.empty): Unit =
  outputs.foreach { output =>
    val target = dir.resolve(output.name)
    Files.createDirectories(target)
    val earlier = previous.get(output.name)
    val kept    =
      earlier.filter(_ => output.status == SbtDownloadFailed).getOrElse(Before(output.status, output.findings))
    Files.writeString(target.resolve("status"), s"${kept.status}\n", ISO_8859_1)
    Files.write(target.resolve("findings"), kept.findings.asJava, ISO_8859_1)
    val timings = from.resolve(output.name).resolve("timings.tsv")
    if (Files.isRegularFile(timings))
      Files.copy(timings, target.resolve("timings.tsv"), StandardCopyOption.REPLACE_EXISTING)
    val version = from.resolve(output.name).resolve("sbt-version")
    Option.when(Files.isRegularFile(version))(Files.readString(version, ISO_8859_1).trim)
      .orElse(earlier.flatMap(_.sbtVersion))
      .foreach(v => Files.writeString(target.resolve("sbt-version"), s"$v\n", ISO_8859_1))
  }

def latestBaseline(artifacts: String, branch: String, exclude: String): Option[String] =
  ujson.read(artifacts)("artifacts").arr.toVector
    .filter { artifact =>
      val run = artifact("workflow_run")
      !artifact("expired").bool && run("head_branch").str == branch && text(run("id")) != exclude
    }
    .sortBy(_("created_at").str)
    .lastOption
    .map(artifact => text(artifact("workflow_run")("id")))

def fenced(lines: Vector[String]): String =
  lines.map(Health.truncated(_).replace("```", "'''")).mkString("```text\n", "\n", "\n```\n")

def regressionExcerpt(output: Output): Vector[String] = {
  val errors = output.log.filter(_.startsWith("[error]"))
  val shown  = if (errors.nonEmpty) errors else if (Health.analysed(output)) output.err else output.log
  s"status ${output.status}" +: shown.takeRight(15)
}

def render(
    all: Vector[Row],
    diffs: Vector[Changes],
    previousRun: Option[String],
    budget: Int,
    supported: Vector[String] = Vector.empty
): String = {
  val out                      = new StringBuilder
  var full                     = false
  def add(block: String): Unit =
    if (!full && out.length + block.length <= budget) out ++= block else full = true

  val unsupported = all.filter(_.unsupported.nonEmpty).sortBy(_.name)
  val failing     = all.filter(_.failures.nonEmpty).sortBy(_.name)
  val regressions = all.filter(_.regressed).sortBy(_.name)
  val red         = all.count(_.red)

  add("# Community build\n\n")
  add(
    if (red == 0) s"Green: no bonsai health failure and no regression across ${all.size} projects.\n\n"
    else
      s"Red: ${failing.size} projects with a bonsai health failure and ${regressions.size} regressions across ${all.size} projects.\n\n"
  )
  add(previousRun.fold("No previous run to compare with, so regressions were not checked.\n\n")(run =>
    s"Compared with the baseline of run $run.\n\n"
  ))
  if (unsupported.nonEmpty)
    add(
      s"${unsupported.size} projects have a Scala 3 module outside what bonsai supports; only their supported modules are judged.\n\n"
    )

  val now    = all.groupMapReduce(_.output.status)(_ => 1)(_ + _)
  val before = all.flatMap(_.before).groupMapReduce(_.status)(_ => 1)(_ + _)
  val known  = Statuses ++ (now.keySet ++ before.keySet).toVector.sorted.filterNot(Statuses.contains)
  add("## Statuses\n\n")
  add(if (previousRun.isDefined) "| status | now | before |\n|---|---|---|\n" else "| status | now |\n|---|---|\n")
  known.filter(s => now.contains(s) || before.contains(s)).foreach { status =>
    add(
      if (previousRun.isDefined) s"| $status | ${now.getOrElse(status, 0)} | ${before.getOrElse(status, 0)} |\n"
      else s"| $status | ${now.getOrElse(status, 0)} |\n"
    )
  }
  val ownBuild = all.count(row =>
    !row.fullyUnsupported && row.output.status != "ok" && row.output.status != SbtDownloadFailed &&
      row.failures.isEmpty
  )
  add(
    s"\nProjects not ok and free of a bonsai health failure (their own build, the clone or the runner): $ownBuild.\n\n"
  )
  val unchecked = now.getOrElse(SbtDownloadFailed, 0)
  if (unchecked > 0)
    add(
      s"$unchecked projects could not download sbt, so they were not checked and keep their previous baseline.\n\n"
    )

  add(s"## Bonsai health failures (${failing.size})\n\n")
  failing.foreach { row =>
    add(s"### ${row.name}\n\nStatus ${row.output.status}; ${row.failures.map(_.kind).mkString(", ")}.\n\n")
    row.failures.foreach(failure => add(s"${failure.kind}\n\n${fenced(failure.evidence)}\n"))
  }

  val range = Scala3.range(supported).fold("")(range => s" ($range)")
  add(s"## Unsupported Scala 3 versions (${unsupported.size})\n\n")
  unsupported.foreach { row =>
    val versions = row.unsupported.map(_.version).distinct.mkString(", ")
    add(s"### ${row.name}\n\nScala 3 $versions is outside what bonsai supports$range.\n\n")
    val names = row.unsupported.map(m => s"${m.name} (${m.scope}): ${m.version}").mkString(", ")
    add(s"Modules: $names.\n\n")
    row.setAside.foreach(failure => add(s"${failure.kind}\n\n${fenced(failure.evidence)}\n"))
  }

  val absent = all.filter(_.missing.nonEmpty).sortBy(_.name)
  add(s"## Classes missing from the project's classpath (${absent.size} projects)\n\n")
  absent.foreach { row =>
    val shown = row.missing.take(10) ++ Option.when(row.missing.size > 10)(s"... and ${row.missing.size - 10} more")
    add(s"### ${row.name}\n\n${fenced(shown)}\n")
  }

  add(s"## Regressions (${regressions.size})\n\n")
  regressions.foreach { row =>
    add(s"### ${row.name}\n\nok before, ${row.output.status} now.\n\n${fenced(regressionExcerpt(row.output))}\n")
  }

  add(s"## Findings against the previous run (${diffs.size} projects changed)\n\n")
  if (previousRun.isEmpty) add("No previous run.\n\n")
  else {
    if (diffs.nonEmpty) {
      add("| project | added | removed |\n|---|---|---|\n")
      diffs.foreach(c => add(s"| ${c.name} | ${c.added.size} | ${c.removed.size} |\n"))
      add("\n")
    }
    diffs.take(25).foreach { c =>
      val lines = c.added.take(15).map("+ " + _) ++ c.removed.take(15).map("- " + _)
      add(s"<details><summary>${c.name}</summary>\n\n${fenced(lines)}\n</details>\n\n")
    }
  }
  if (full) out ++= s"\n(output cut at $budget bytes; the community-report artifact has it whole)\n"
  out.toString
}

def renderDiff(diffs: Vector[Changes]): String =
  diffs.map { c =>
    s"== ${c.name}\n" + (c.added.map("+ " + _) ++ c.removed.map("- " + _)).mkString("", "\n", "\n")
  }.mkString
