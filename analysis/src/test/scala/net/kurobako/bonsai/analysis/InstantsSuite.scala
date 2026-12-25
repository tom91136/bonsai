package net.kurobako.bonsai.analysis

import java.nio.file.Files
import net.kurobako.bonsai.java.Model as JavaModel
import net.kurobako.bonsai.testing.*

class InstantsSuite extends AnalysisSuite {
  private def findings(result: Extraction.Result): Vector[Finding] =
    Report.findings(result).filter(_.rule.id == "mixed-instant-precision")

  private def callers(found: Vector[Finding]): Vector[String] = found.map(_.detail.takeWhile(_ != ' ')).sorted

  private val Effect =
    "cats/effect/IO.scala" ->
      """package cats.effect
        |final class IO[A] {
        |  def map[B](f: A => B): IO[B]         = ???
        |  def flatMap[B](f: A => IO[B]): IO[B] = ???
        |}
        |object IO {
        |  def apply[A](value: => A): IO[A]           = ???
        |  def realTimeInstant: IO[java.time.Instant] = ???
        |}""".stripMargin

  private val Header =
    """import cats.effect.IO
      |import java.time.Clock
      |import java.time.Instant
      |import java.time.temporal.ChronoUnit
      |import scala.math.Ordering.Implicits.infixOrderingOps
      |""".stripMargin

  test("a clock reading compared with an instant read back in milliseconds is reported") {
    val found = findings(extract(Seq(
      Effect,
      "crawl/Crawl.scala" ->
        s"""package crawl
           |$Header
           |case class Task(id: String, finished: Instant)
           |case class Row(finished: Option[Instant])
           |object Archive {
           |  def read(id: String, millis: Long): Task = Task(id, Instant.ofEpochMilli(millis))
           |  def row(millis: Option[Long]): Row       = Row(millis.map(Instant.ofEpochMilli(_)))
           |  def last(millis: Long): Instant          = Instant.ofEpochMilli(millis)
           |  def began: IO[Instant]                   = IO.realTimeInstant
           |}
           |object Crawler {
           |  def pass(tasks: IO[List[Task]]): IO[List[Task]] =
           |    for {
           |      started <- IO.realTimeInstant
           |      all     <- tasks
           |    } yield all.filter(_.finished.isBefore(started))
           |  def optional(row: Row): IO[Boolean] = Archive.began.map(started => row.finished.exists(_.isAfter(started)))
           |  def expired(millis: Long): Boolean = Instant.now().isAfter(Instant.ofEpochMilli(millis))
           |  def local(): Boolean = {
           |    val now  = Instant.now()
           |    val back = Instant.ofEpochMilli(now.toEpochMilli)
           |    back.isBefore(now)
           |  }
           |  def equal(clock: Clock): Boolean = clock.instant() == Instant.now().truncatedTo(ChronoUnit.MILLIS)
           |  def compared(millis: Long): Int  = Instant.now().compareTo(Archive.last(millis))
           |  def ordered(millis: Long): Boolean = IO(Instant.now()) != null && Archive.last(millis) < Instant.now()
           |  def latest(millis: Long): Instant = Ordering[Instant].max(Archive.last(millis), Instant.now().plusSeconds(1))
           |}""".stripMargin
    )))
    assertEquals(
      callers(found),
      Vector(
        "Crawler.compared",
        "Crawler.equal",
        "Crawler.expired",
        "Crawler.latest",
        "Crawler.local",
        "Crawler.optional",
        "Crawler.ordered",
        "Crawler.pass"
      )
    )
    assert(found.forall(_.level == Finding.Level.Info))
    assertEquals(
      found.filter(_.detail.startsWith("Crawler.pass")).map(_.detail),
      Vector(
        "Crawler.pass compares a clock reading with a truncated instant by isBefore, so two events of one " +
          "millisecond can seem out of order; truncate the reading to the same unit"
      )
    )
  }

  test("instants of one precision, truncated readings, and unknown instants are left alone") {
    val found = findings(extract(Seq(
      Effect,
      "same/Same.scala" ->
        s"""package same
           |$Header
           |case class Seen(at: Instant)
           |case class Free(at: Instant)
           |object Same {
           |  def stored(millis: Long): Seen     = Seen(Instant.ofEpochMilli(millis))
           |  def fresh(): Free                  = Free(Instant.now())
           |  def passed(at: Instant): Free       = Free(at)
           |  def both(a: Long, b: Long): Boolean = Instant.ofEpochMilli(a).isBefore(Instant.ofEpochMilli(b))
           |  def clocks(): Boolean              = Instant.now().isBefore(Instant.now())
           |  def cut(millis: Long): Boolean     =
           |    Instant.now().truncatedTo(ChronoUnit.MILLIS).isBefore(Instant.ofEpochMilli(millis))
           |  def fine(): Boolean                = Instant.now().truncatedTo(ChronoUnit.MICROS).isAfter(Instant.now())
           |  def parameter(seen: Seen, at: Instant): Boolean = seen.at.isBefore(at)
           |  def mixed(seen: Seen, free: Free): Boolean      = seen.at.isBefore(free.at)
           |  def branch(seen: Seen, late: Boolean): Boolean  =
           |    seen.at.isBefore(if (late) Instant.now() else Instant.EPOCH)
           |}""".stripMargin
    )))
    assertEquals(found.map(_.detail), Vector.empty)
  }

  test("an instant passed to a parameter is followed where every call of it agrees") {
    val found = findings(extract(Seq(
      Effect,
      "pass/Pass.scala" ->
        s"""package pass
           |$Header
           |case class Task(finished: Instant)
           |trait Visitor { def visit(at: Instant): Boolean }
           |object Only extends Visitor { def visit(at: Instant): Boolean = Instant.ofEpochMilli(0L).isBefore(at) }
           |object Archive {
           |  def task(millis: Long): Task = Task(Instant.ofEpochMilli(millis))
           |  def began: IO[Instant]       = IO.realTimeInstant
           |}
           |object Crawler {
           |  def crawl(tasks: List[Task], started: Instant): List[Task] = tasks.filter(_.finished.isBefore(started))
           |  def run(tasks: List[Task]): IO[List[Task]] = Archive.began.flatMap(started => IO(crawl(tasks, started)))
           |  def later(task: Task, started: Instant): Boolean = task.finished.isAfter(started)
           |  def eta(task: Task): IO[Boolean]    = Archive.began.map(later(task, _))
           |  def stale(read: Instant): Boolean   = Instant.now().isAfter(read)
           |  def check(millis: Long): Boolean    = stale(Instant.ofEpochMilli(millis))
           |  def loop(started: Instant, left: Int): Boolean =
           |    if (left == 0) Instant.ofEpochMilli(0L).isBefore(started) else loop(started, left - 1)
           |  def go(): Boolean                   = loop(Instant.now(), 3)
           |  def same(at: Instant): Instant      = at
           |  def returned(task: Task): Boolean   = task.finished.isBefore(same(Instant.now()))
           |  def only(): Boolean                 = Only.visit(Instant.now())
           |}""".stripMargin
    )))
    assertEquals(
      callers(found),
      Vector("Crawler.crawl", "Crawler.later", "Crawler.loop", "Crawler.returned", "Crawler.stale", "Only.visit")
    )
  }

  test("a parameter that some call leaves unknown, or that code outside the build calls, is unknown") {
    val found = findings(extract(Seq(
      Effect,
      "open/Open.scala" ->
        s"""package open
           |$Header
           |trait Visitor { def visit(at: Instant): Boolean }
           |object Stored extends Visitor { def visit(at: Instant): Boolean = Instant.ofEpochMilli(0L).isBefore(at) }
           |object Order extends (Instant => Boolean) {
           |  def apply(at: Instant): Boolean = Instant.ofEpochMilli(0L).isBefore(at)
           |}
           |object Calls {
           |  def either(at: Instant): Boolean   = Instant.ofEpochMilli(0L).isBefore(at)
           |  def guessed(at: Instant): Boolean  = Instant.ofEpochMilli(0L).isBefore(at)
           |  def uncalled(at: Instant): Boolean = Instant.ofEpochMilli(0L).isBefore(at)
           |  def turns(at: Instant, left: Int): Boolean =
           |    if (left == 0) Instant.ofEpochMilli(0L).isBefore(at) else turns(at, left - 1)
           |  def since(at: Instant = Instant.EPOCH): Boolean = Instant.ofEpochMilli(0L).isBefore(at)
           |  def probed(at: Instant): Boolean   = Instant.ofEpochMilli(0L).isBefore(at)
           |  def seeded(at: Instant): Boolean   = Instant.ofEpochMilli(0L).isBefore(at)
           |  def assumed(found: Boolean = seeded(Instant.ofEpochMilli(1L))): Boolean = found
           |  def go(visitor: Visitor, at: Instant): Boolean =
           |    Stored.visit(Instant.now()) && visitor.visit(Instant.ofEpochMilli(1L)) && Order(Instant.now()) &&
           |      either(Instant.now()) && either(Instant.ofEpochMilli(1L)) && guessed(Instant.now()) && guessed(at) &&
           |      since(Instant.now()) && since() && probed(Instant.now()) && Facade.probed(Instant.ofEpochMilli(1L)) &&
           |      seeded(Instant.now()) && assumed()
           |}
           |object Facade {
           |  export Calls.probed
           |}""".stripMargin
    )))
    assertEquals(found.map(_.detail), Vector.empty)
  }

  test("a parameter that Java code calls is unknown") {
    Scratch.using("bonsai-") { directory =>
      val scala = compile(
        directory.resolve("scala"),
        Seq(
          "Seen.scala" ->
            """package lib
              |import java.time.Instant
              |object Seen {
              |  def called(at: Instant): Boolean = Instant.ofEpochMilli(0L).isBefore(at)
              |  def kept(at: Instant): Boolean   = Instant.ofEpochMilli(0L).isBefore(at)
              |  def go(): Boolean                = called(Instant.now()) && kept(Instant.now())
              |}""".stripMargin
        ),
        Vector.empty
      )
      val java = Seq(
        "demo/Caller.java" ->
          """package demo;
            |
            |public class Caller {
            |  public static void main(String[] args) { lib.Seen.called(java.time.Instant.EPOCH); }
            |}
            |""".stripMargin
      )
      write(directory.resolve("java"), java)
      val classes = Files.createDirectories(directory.resolve("java-classes"))
      val model   = directory.resolve("java-model.tsv")
      JavaModel.write(
        javac(java.map((name, _) => directory.resolve("java").resolve(name)), classes, classpath :+ scala),
        model
      )
      val manifest = Manifest(
        Vector(Output("m", Output.Scope.Main, scala), Output("j", Output.Scope.Main, classes)),
        scoped(Map("m" -> classpath, "j" -> (classpath :+ scala))),
        Set.empty,
        models = Vector(Output("j", Output.Scope.Main, model)),
        jdk = targetJdk
      )
      val result = Extraction.read(manifest).fold(errors => fail(errors.mkString("\n")), identity)
      assertEquals(callers(findings(result)), Vector("Seen.kept"))
    }
  }

  test("a function value applied, an element picked, and a default left in place are not clock readings") {
    val found = findings(extract(Seq(
      Effect,
      "other/Other.scala" ->
        s"""package other
           |$Header
           |case class Row(at: Instant = Instant.EPOCH)
           |case class Kept(at: Instant)
           |object Other {
           |  val shift: Instant => Instant = _.truncatedTo(ChronoUnit.MILLIS)
           |  def shifted(millis: Long): Boolean = Instant.ofEpochMilli(millis).isBefore(shift(Instant.now()))
           |  def fresh(): Row                   = Row(Instant.now())
           |  def blank(): Row                   = Row()
           |  def defaulted(row: Row): Boolean   = Instant.ofEpochMilli(0L).isBefore(row.at)
           |  def first(): Kept                  = Kept(Instant.now())
           |  def picked(past: List[Instant]): Kept = Kept(past(0))
           |  def old(kept: Kept): Boolean       = Instant.ofEpochMilli(0L).isBefore(kept.at)
           |}""".stripMargin
    )))
    assertEquals(found.map(_.detail), Vector.empty)
  }

  private def node(name: String) =
    Node(name, "m", Output.Scope.Main, "P.scala", line = 1, generated = false, exported = false, outer = None)

  test("fields and results that fork, rejoin, and loop are each followed once") {
    def field(name: String): Instants.Origin.Field = Instants.Origin.Field("p.Row", name)
    def result(name: String)                       = Instants.Origin.Result(name)
    def stored(name: String, origins: Instants.Origin*): Instants.Keyed[Instants.Origin.Field] =
      Instants.Keyed(field(name), origins.toSet)
    def returns(name: String, origins: Instants.Origin*) = Instants.Keyed(name, origins.toSet)
    val steps                                            = (0 until 40).toVector
    val fields                                           = steps.flatMap(step =>
      Vector(
        stored(s"f$step", result(s"a$step")),
        stored(s"f$step", result(s"b$step")),
        stored(s"g$step", field(s"f${step + 1}")),
        stored(s"h$step", field(s"f${step + 1}"))
      )
    ) ++ Vector(
      stored("f40", Instants.Origin.Clock),
      stored("f40", field("f0")),
      stored("x", field("y")),
      stored("x", Instants.Origin.Clock),
      stored("y", field("x"))
    )
    val results = steps.flatMap(step =>
      Vector(
        returns(s"a$step", field(s"g$step")),
        returns(s"b$step", field(s"h$step")),
        returns(s"r$step", result(s"s$step"), result(s"t$step")),
        returns(s"s$step", result(s"r${step + 1}")),
        returns(s"t$step", result(s"r${step + 1}"))
      )
    ) ++ Vector(returns("r40", Instants.Origin.Truncated, result("r0")))
    val compared = Vector("f0", "x", "y").map(name =>
      Instants.Comparison(
        left = Set(field(name)),
        right = Set(result("r0")),
        operator = "isBefore",
        caller = s"C.$name",
        node = "p.C",
        line = 1
      )
    )
    val model = Instants.Model(
      fields,
      results,
      passes = Vector.empty,
      methods = Vector.empty,
      invoked = Set.empty,
      compared
    )
    assertEquals(
      Instants.findings(model, Map("p.C" -> node("p.C")), javaCalls = Set.empty).map(_.detail.takeWhile(_ !=
        ' ')).sorted,
      Vector("C.f0", "C.x", "C.y")
    )
  }
}
