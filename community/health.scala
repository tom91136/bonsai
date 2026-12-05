// What one project left in its output directory, and whether bonsai or the project's own build is behind a bad result.

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.Files
import java.nio.file.Path
import scala.jdk.CollectionConverters.*

case class Failure(kind: String, evidence: Vector[String], source: Option[String] = None)

case class Scala3Module(id: String, name: String, scope: String, version: String)

case class Manifest(
    id: String,
    modules: Vector[Scala3Module],
    err: Vector[String],
    out: Vector[String],
    exit: Option[Int]
)

case class Output(
    name: String,
    status: String,
    log: Vector[String],
    err: Vector[String],
    crash: Vector[String],
    runs: Vector[(String, Int)],
    failing: Set[String],
    findings: Vector[String],
    manifests: Vector[Manifest] = Vector.empty,
    csErr: Vector[String] = Vector.empty,
    build: Option[Int] = None
) {
  def modules: Vector[Scala3Module] = manifests.flatMap(_.modules)
  def lines: Vector[String]         = (log ++ err).distinct
}

def listed(dir: Path, keep: Path => Boolean): Vector[Path] =
  if (Files.isDirectory(dir)) {
    val stream = Files.list(dir)
    try stream.iterator.asScala.filter(keep).toVector.sortBy(_.toString)
    finally stream.close()
  } else Vector.empty

object Output {
  private val ansi          = "\u001B\\[[0-9;]*[A-Za-z]".r
  private val scala3Library = ".*scala3-library_3-([^/]+)\\.jar$".r

  private def lines(file: Path): Vector[String] =
    if (Files.isRegularFile(file)) Files.readAllLines(file, ISO_8859_1).asScala.toVector.map(ansi.replaceAllIn(_, ""))
    else Vector.empty

  private def withSuffix(dir: Path, suffix: String): Vector[Path] =
    listed(dir, _.getFileName.toString.endsWith(suffix))

  private def buildCode(dir: Path): Option[Int] =
    lines(dir.resolve("meta.tsv")).flatMap(_.split('\t') match {
      case Array("build", code) => code.toIntOption
      case _                    => None
    }).headOption

  private def modules(id: String, file: Path): Vector[Scala3Module] =
    lines(file).flatMap { line =>
      if (line.startsWith("classpath\t")) line.split('\t') match {
        case Array(_, name, scope, entry) =>
          entry match {
            case scala3Library(version) => Some(Scala3Module(id, name, scope, version))
            case _                      => None
          }
        case _ => None
      }
      else None
    }

  def read(dir: Path): Output = {
    val info = dir.resolve("info")
    val runs = lines(info.resolve("runs.tsv")).flatMap(_.split('\t') match {
      case Array(id, exit, _*) => exit.toIntOption.map(id -> _)
      case _                   => None
    })
    val outputs   = withSuffix(info, "manifest.tsv.out").map(file => file -> lines(file))
    val exits     = runs.toMap
    val manifests = withSuffix(dir.resolve("manifests"), ".tsv").map { file =>
      val id = file.getFileName.toString
      Manifest(id, modules(id, file), lines(info.resolve(s"$id.err")), lines(info.resolve(s"$id.out")), exits.get(id))
    }
    Output(
      name = dir.getFileName.toString,
      status = lines(dir.resolve("status")).headOption.map(_.takeWhile(_ != ':').trim).filter(_.nonEmpty)
        .getOrElse("missing"),
      log = lines(dir.resolve("build.log")),
      err = withSuffix(info, ".err").flatMap(lines(_)),
      crash = lines(dir.resolve("crash.txt")),
      runs = runs,
      failing = outputs.collect {
        case (file, out) if out.exists(_.startsWith("error\t")) => file.getFileName.toString.stripSuffix(".out")
      }.toSet,
      findings = outputs.flatMap(_._2).sorted,
      manifests = manifests,
      csErr = lines(info.resolve("cs.err")),
      build = buildCode(dir)
    )
  }
}

object Scala3 {
  private val version = "^(\\d+)\\.(\\d+)\\..*$".r

  private def line(text: String): Option[(Int, Int)] = text match {
    case version(major, minor) if !text.contains("-") => Some(major.toInt -> minor.toInt)
    case _                                            => None
  }

  def oldest(supported: Vector[String]): Option[(Int, Int)] = supported.flatMap(line).minOption

  def range(supported: Vector[String]): Option[String] =
    oldest(supported).map((major, minor) => s"$major.$minor and newer")

  private def outside(text: String, floor: Option[(Int, Int)]): Boolean =
    (line(text), floor) match {
      case (None, _)                                                => true
      case (Some(_), None)                                          => false
      case (Some((major, minor)), Some((oldestMajor, oldestMinor))) =>
        major < oldestMajor || major == oldestMajor && minor < oldestMinor
    }

  def unsupportedModules(modules: Vector[Scala3Module], supported: Vector[String]): Vector[Scala3Module] = {
    val floor = oldest(supported)
    modules.filter(module => outside(module.version, floor))
  }
}

object Health {
  val Shown = 6

  private val banner  = "bonsai: \\w+ mode, \\d+ of \\d+ analysis rules active".r
  private val phrases = Vector("could not be read", "could not be analysed", "cannot be unpickled")
  private val stops   = Set("timeout", "oom", "killed")
  private val frame   = "^\\s+at net\\.kurobako\\.bonsai\\.".r
  private val absent  = Vector(
    "^note: undefined: .+ # -?\\d+: .+ at readTasty$".r,
    "^note: .+ could not be \\w+: dotty\\.tools\\.dotc\\.core\\.MissingType: .*$".r,
    "^note: could not read library bodies of \\S+(?:, \\S+)* in .+$".r
  )
  private val rerun = "^(\\[\\w+\\]\\s+)?read in \\d+ groups: ".r

  def missingClass(line: String): Boolean = absent.exists(_.matches(line))

  def clash(line: String): Boolean =
    rerun.findPrefixOf(line).isEmpty &&
      (line.contains("is a class in") && line.contains("a package in") ||
        line.contains("is a class and a package on the classpath"))

  def missing(output: Output): Vector[String] = output.lines.filter(missingClass)

  def truncated(line: String): String = {
    val ascii = line.map(c => if (c < ' ' && c != '\t' || c > '~') '?' else c)
    if (ascii.length > 300) ascii.take(297) + "..." else ascii
  }

  def limited(hits: Vector[String], shown: Int = Shown): Vector[String] =
    hits.take(shown) ++ Option.when(hits.size > shown)(s"... and ${hits.size - shown} more")

  def analysed(output: Output)
      : Boolean = (output.log.iterator ++ output.err.iterator).exists(banner.findFirstIn(_).isDefined)

  private def thrown(log: Vector[String]): Vector[String] = {
    val first = log.indexWhere(frame.findFirstIn(_).isDefined)
    if (first < 0) Vector.empty
    else {
      val header = log.take(first).reverseIterator.find(l => !l.startsWith(" ") && !l.startsWith("\t")).toVector
      header ++ log.drop(first).takeWhile(frame.findFirstIn(_).isDefined).take(4)
    }
  }

  def assess(output: Output): Vector[Failure] = {
    val all   = output.lines
    val ran   = analysed(output)
    val inLog = output.log.toSet
    val inCs  = output.csErr.toSet

    def sourceOf(line: String): Option[String] = {
      val ids = output.manifests.filter(m => m.err.contains(line) || m.out.contains(line)).map(_.id).distinct
      if (ids.size == 1 && !inLog(line) && !inCs(line)) Some(ids.head) else None
    }

    def grouped(kind: String, lines: Vector[String]): Vector[Failure] =
      lines.groupBy(sourceOf).toVector.sortBy(_._1.getOrElse("")).map { case (source, hits) =>
        Failure(kind, limited(hits), source)
      }

    val uncaught = (output.log ++ output.err).dropWhile(
      banner.findFirstIn(_).isEmpty
    ).filter(_.startsWith("Exception in thread"))
    val exits = output.runs.collect {
      case (id, code) if code != 0 && !output.failing(id) =>
        Failure("crash", Vector(s"the analysis of $id exited with $code"), Some(id))
    }
    val jvm   = if (ran) output.crash.filter(l => l.startsWith("== ") && l.contains("hs_err_pid")) else Vector.empty
    val crash = grouped(
      "crash",
      thrown(output.log ++ output.err) ++ (if (uncaught.isEmpty) Vector.empty else limited(uncaught))
    ) ++ exits ++ jvm.map(line => Failure("crash", Vector(line), None))
    val stopped = Option.when(ran && stops.contains(output.status))(
      Failure("stopped", s"status ${output.status} while the analysis was running" +: output.err.takeRight(3))
    )

    grouped(
      "problem",
      all.filter(l =>
        l.startsWith("problem: ") || !missingClass(l) && (l.startsWith("note: ") || phrases.exists(l.contains))
      )
    ) ++ grouped("clash", all.filter(clash)) ++ crash ++ stopped
  }
}
