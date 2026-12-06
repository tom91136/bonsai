package net.kurobako.bonsai.analysis

class CounterpartsSuite extends AnalysisSuite {
  private def findings(
      main: Seq[(String, String)],
      test: Seq[(String, String)] = Nil
  ): Vector[Finding] = {
    val result = extract(main, test)
    Structures.findings(result.structures, result.graph)
  }

  private def of(found: Vector[Finding], rule: Finding.Rule): Vector[Finding] = found.filter(_.rule == rule)

  private val Mirroring =
    """package conv
      |enum Outcome[+R] {
      |  case Done(value: R)
      |  case Failed(error: Throwable)
      |  case Rejected(reason: String)
      |}
      |enum Result {
      |  case Converted(bytes: Int)
      |  case Failed(message: String)
      |  case Rejected(reason: String)
      |}
      |enum Verdict {
      |  case Kept
      |  case Lost(reason: String)
      |}
      |object Runner {
      |  def toResult(outcome: Outcome[Result]): Result = outcome match {
      |    case Outcome.Done(result)       => result
      |    case Outcome.Failed(error)      => Result.Failed(error.getMessage)
      |    case Outcome.Rejected(because) => Result.Rejected(because)
      |  }
      |  def toVerdict(outcome: Outcome[Verdict]): Verdict = outcome match {
      |    case Outcome.Done(verdict)  => verdict
      |    case Outcome.Failed(error)  => Verdict.Lost(error.getMessage)
      |    case Outcome.Rejected(why)  => Verdict.Lost(why)
      |  }
      |  def renamed(result: Result): Verdict = result match {
      |    case Result.Converted(_) => Verdict.Kept
      |    case Result.Failed(m)    => Verdict.Lost(m)
      |    case Result.Rejected(m)  => Verdict.Lost(m)
      |  }
      |}""".stripMargin

  test("a match that turns cases into same-named cases of another enum mirrors it") {
    val found = of(findings(Seq("Mirroring.scala" -> Mirroring)), Finding.Rule.MirroredCases)
    assertEquals(found.size, 1, found.mkString("\n"))
    assertEquals(found.head.level, Finding.Level.Info)
    assert(
      found.head.detail.startsWith("Runner.toResult turns Failed, Rejected of Outcome into the cases of Result"),
      found.head.detail
    )
  }

  private val Families =
    """package fam
      |object Pipeline {
      |  case class Job(id: Int)
      |  case class Plan(jobs: Vector[Job])
      |  case class Report(plan: Plan)
      |  enum Result { case Kept; case Lost }
      |}
      |object Video {
      |  case class Job(path: String)
      |  case class Plan(jobs: Vector[Job])
      |  case class Report(plan: Plan)
      |  enum Result { case Kept; case Replaced }
      |}
      |object Misc {
      |  case class Job(name: String)
      |  case class Plan(steps: Int)
      |  case class Other(count: Int)
      |}""".stripMargin

  test("objects that define the same nested types are a parallel family") {
    val found = of(findings(Seq("Families.scala" -> Families)), Finding.Rule.ParallelFamily)
    assertEquals(
      found.map(_.detail.takeWhile(_ != ';')),
      Vector("Pipeline and Video both define Job, Plan, Report, Result")
    )
    assertEquals(found.head.level, Finding.Level.Info)
  }

  private val Determined =
    """package det
      |enum Kind { case Convert, Recode, Sweep }
      |enum Mode { case Fast, Slow }
      |case class Job(id: Int, kind: Kind, nested: Boolean, depth: Int)
      |case class Config(mode: Mode, verbose: Boolean)
      |object Planner {
      |  def planRoot(names: Vector[String]): Vector[Job] = {
      |    var id   = 0
      |    val jobs = Vector.newBuilder[Job]
      |    def job(kind: Kind, nested: Boolean, depth: Int): Unit = {
      |      jobs += Job(id, kind, nested, depth)
      |      id += 1
      |    }
      |    names.foreach { name =>
      |      if (name.endsWith(".zip")) job(Kind.Recode, false, name.length)
      |      else if (name.endsWith(".rar")) job(Kind.Recode, false, 2)
      |      else if (name.endsWith(".tar")) job(Kind.Recode, false, 3)
      |      else if (name.endsWith(".7z")) job(Kind.Convert, name.length > 3, 1)
      |      else if (name.isEmpty) job(Kind.Convert, false, 1)
      |      else job(Kind.Sweep, name.length > 4, 0)
      |    }
      |    jobs.result()
      |  }
      |  def configs(flag: Boolean): Vector[Config] =
      |    Vector(Config(Mode.Fast, true), Config(Mode.Fast, false), Config(Mode.Slow, flag), Config(Mode.Slow, true))
      |}""".stripMargin

  test("a field a case of another field fixes is determined by it, also through a local helper") {
    val result = extract(Seq("Determined.scala" -> Determined))
    val found  = of(Algebra.findings(result.algebra, result.graph.nodes), Finding.Rule.CaseDeterminedField)
    assertEquals(
      found.map(_.detail.takeWhile(_ != ';')),
      Vector("Job.nested is always False when kind is Recode across 3 constructions")
    )
    assertEquals(found.head.level, Finding.Level.Info)
  }

  private def planned(recodes: Int) = {
    val calls = (1 to recodes).map(index =>
      s"""else if (e.startsWith("r$index")) job(e, Kind.Recode, nested = false)"""
    )
    s"""enum Kind { case Convert, Recode }
       |case class Job(id: Int, source: String, kind: Kind, nested: Boolean)
       |object Planner {
       |  def planRoot(names: Vector[String], hint: Boolean): Vector[Job] = {
       |    var id   = 0
       |    val jobs = Vector.newBuilder[Job]
       |    def job(source: String, kind: Kind, nested: Boolean): Unit = {
       |      jobs += Job(id, source, kind, nested)
       |      id += 1
       |    }
       |    names.foreach { e =>
       |      if (e.isEmpty) job(e, Kind.Convert, hint)
       |      else if (e.startsWith("c")) job(e, Kind.Convert, e.length > 3)
       |      ${calls.mkString("\n      ")}
       |    }
       |    jobs.result()
       |  }
       |}""".stripMargin
  }

  private def determined(recodes: Int): Vector[String] = {
    val result = extract(Seq("Planned.scala" -> planned(recodes)))
    of(Algebra.findings(result.algebra, result.graph.nodes), Finding.Rule.CaseDeterminedField).map(_.detail)
  }

  test("a field a named argument fixes through a helper is determined by a case constructed three times") {
    val found = determined(3)
    assertEquals(
      found.map(_.takeWhile(_ != ';')),
      Vector("Job.nested is always False when kind is Recode across 3 constructions")
    )
  }

  test("a case constructed once or twice does not determine a field, however the helper is called") {
    assertEquals(determined(1), Vector.empty)
    assertEquals(determined(2), Vector.empty)
  }

  test("a field that copies set on spines of either case is not determined by the case, one no copy sets still is") {
    val result = extract(Seq("Spine.scala" ->
      """package spine
        |enum Via { case Jdk, Par }
        |case class Spine(via: Via, stages: List[Int], context: Option[String], parallel: Option[Boolean], note: Option[String])
        |object Spine {
        |  def source(via: Via): Spine = Spine(via, Nil, None, None, None)
        |  def jdk(): Vector[Spine] =
        |    Vector(Spine(Via.Jdk, Nil, None, None, None), Spine(Via.Jdk, List(1), None, None, None), Spine(Via.Jdk, List(2), None, None, None))
        |  def par(): Spine = Spine(Via.Par, Nil, None, None, Some("p"))
        |  def parallel(s: Spine): Spine = s.copy(parallel = Some(true))
        |  def on(s: Spine, c: String): Spine = s.copy(context = Some(c))
        |}""".stripMargin))
    assertEquals(
      of(Algebra.findings(result.algebra, result.graph.nodes), Finding.Rule.CaseDeterminedField)
        .map(_.detail.takeWhile(_ != ';')),
      Vector("Spine.note is always Absent when via is Jdk across 3 constructions")
    )
  }
}
