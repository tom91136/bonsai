package net.kurobako.bonsai.analysis

class TimeUnitsSuite extends AnalysisSuite {
  private def findings(result: Extraction.Result): Vector[Finding] =
    Report.findings(result).filter(_.rule.id == "mixed-time-units")

  private val Header =
    """import java.time.Instant
      |import java.time.temporal.ChronoUnit
      |import scala.concurrent.duration.FiniteDuration
      |""".stripMargin

  test("bare Long fields of one package that are built from two time units are reported") {
    val found = findings(extract(Seq(
      "pace/Schema.scala" ->
        s"""package pace
           |$Header
           |object Schema {
           |  case class RequestPaceRow(name: String, nextAt: Long)
           |  case class AccountCooldownRow(account: String, endsAt: Long)
           |  case class CrawlRow(subject: String, fetchedAt: Long)
           |}
           |object Pace {
           |  def reserve(interval: FiniteDuration, now: Instant): Schema.RequestPaceRow = {
           |    val current = ChronoUnit.MICROS.between(Instant.EPOCH, now)
           |    val start   = math.max(current, 0L)
           |    Schema.RequestPaceRow("upstream", start + interval.toMicros)
           |  }
           |  def cool(account: String, wait: FiniteDuration): Schema.AccountCooldownRow =
           |    Schema.AccountCooldownRow(account, System.currentTimeMillis() + wait.toMillis)
           |  def crawled(subject: String, at: Instant): Schema.CrawlRow =
           |    Schema.CrawlRow(subject, at.toEpochMilli)
           |}""".stripMargin
    )))
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        "AccountCooldownRow.endsAt is a Long of milliseconds, but the same package keeps RequestPaceRow.nextAt in " +
          "microseconds; keep one unit, or store an Instant or a FiniteDuration",
        "CrawlRow.fetchedAt is a Long of milliseconds, but the same package keeps RequestPaceRow.nextAt in " +
          "microseconds; keep one unit, or store an Instant or a FiniteDuration",
        "RequestPaceRow.nextAt is a Long of microseconds, but the same package keeps AccountCooldownRow.endsAt, " +
          "CrawlRow.fetchedAt in milliseconds; keep one unit, or store an Instant or a FiniteDuration"
      )
    )
    assert(found.forall(_.level == Finding.Level.Warning))
  }

  test("the system clock alone gives milliseconds") {
    val found = findings(extract(Seq(
      "pace/Clocks.scala" ->
        s"""package pace
           |$Header
           |case class Token(issuedAt: Long)
           |case class Session(expiresAt: Long)
           |object Clocks {
           |  def issued: Token                   = Token(System.currentTimeMillis())
           |  def session(until: Instant): Session = Session(until.getEpochSecond)
           |}""".stripMargin
    )))
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        "Session.expiresAt is a Long of seconds, but the same package keeps Token.issuedAt in milliseconds; keep one " +
          "unit, or store an Instant or a FiniteDuration",
        "Token.issuedAt is a Long of milliseconds, but the same package keeps Session.expiresAt in seconds; keep one " +
          "unit, or store an Instant or a FiniteDuration"
      )
    )
  }

  test("a copy that stores a unit counts as a construction") {
    val found = findings(extract(Seq(
      "pace/Rows.scala" ->
        s"""package pace
           |$Header
           |case class Pace(name: String, nextAt: Long)
           |case class Cooldown(account: String, endsAt: Long)
           |object Rows {
           |  def next(row: Pace, interval: FiniteDuration): Pace = row.copy(nextAt = interval.toNanos)
           |  def cool(row: Cooldown, until: Instant): Cooldown = row.copy(endsAt = until.getEpochSecond)
           |}""".stripMargin
    )))
    assertEquals(found.map(_.node.name.split('.').last).sorted, Vector("Cooldown", "Pace"))
  }

  test("a count read from a call that takes a converted argument has no unit") {
    val found = findings(extract(Seq(
      "frontier/Frontier.scala" ->
        s"""package frontier
           |$Header
           |case class Size(waiting: Long, known: Long)
           |case class Pace(name: String, nextAt: Long)
           |object Frontier {
           |  def runRaw(sql: String, parameters: Seq[Long]): Seq[(Long, Long)] = parameters.map(p => (p, p))
           |  def size(began: Instant): Size = {
           |    val hops = runRaw("SELECT hops, count(*)", Seq(began.toEpochMilli)).toVector
           |    Size(waiting = hops.map((waiting, _) => waiting).sum, known = hops.map((_, known) => known).sum)
           |  }
           |  def pace(interval: FiniteDuration, now: Instant): Pace = {
           |    val start = math.max(ChronoUnit.MICROS.between(Instant.EPOCH, now), 0L)
           |    Pace("upstream", start + interval.toMicros)
           |  }
           |}""".stripMargin
    )))
    assertEquals(found.map(_.detail), Vector.empty)
  }

  test("a call that passes a unit to a parameter whose body reads another is reported") {
    val found = findings(extract(Seq(
      "lease/Lease.scala" ->
        s"""package lease
           |$Header
           |import java.util.concurrent.TimeUnit
           |import scala.concurrent.duration.*
           |case class Lease(endsAt: Long)
           |object Clock {
           |  def parsed(at: Long): Instant = Instant.ofEpochMilli(at)
           |  def waited(span: Long): FiniteDuration = FiniteDuration(span, TimeUnit.MILLISECONDS)
           |  def paused(span: Long): FiniteDuration = (span + 1L).millis
           |  def held(end: Long): Lease = Lease(end)
           |  def relayed(at: Long): Instant = parsed(at)
           |}
           |object Calls {
           |  def lease(now: Instant): Lease = Lease(now.toEpochMilli)
           |  def parsed(wait: FiniteDuration): Instant = Clock.parsed(wait.toMicros)
           |  def waited(wait: FiniteDuration): FiniteDuration = Clock.waited(wait.toNanos)
           |  def paused(wait: FiniteDuration): FiniteDuration = {
           |    val seconds = wait.toSeconds
           |    Clock.paused(seconds)
           |  }
           |  def held(now: Instant): Lease = Clock.held(now.getEpochSecond)
           |  def relayed(wait: FiniteDuration): Instant = Clock.relayed(at = wait.toHours)
           |  def fine(wait: FiniteDuration): Instant = Clock.parsed(wait.toMillis)
           |}""".stripMargin
    )))
    val remedy = "keep one unit, or pass an Instant or a FiniteDuration"
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        s"Calls.held passes seconds to Clock.held(end), which reads milliseconds; $remedy",
        s"Calls.parsed passes microseconds to Clock.parsed(at), which reads milliseconds; $remedy",
        s"Calls.paused passes seconds to Clock.paused(span), which reads milliseconds; $remedy",
        s"Calls.relayed passes hours to Clock.relayed(at), which reads milliseconds; $remedy",
        s"Calls.waited passes nanoseconds to Clock.waited(span), which reads milliseconds; $remedy"
      )
    )
    assert(found.forall(_.node.name == "lease.Calls"))
    assertEquals(found.map(_.node.line).distinct.size, 5)
    assert(found.forall(_.level == Finding.Level.Warning))
  }

  test("a parameter that callers give different units is reported") {
    val found = findings(extract(Seq(
      "log/Log.scala" ->
        s"""package log
           |$Header
           |object Log {
           |  def record(elapsed: Long): String = s"took $$elapsed"
           |}
           |object Calls {
           |  def first(wait: FiniteDuration): String = Log.record(wait.toMillis)
           |  def second(wait: FiniteDuration): String = Log.record(wait.toNanos)
           |}""".stripMargin
    )))
    assertEquals(
      found.map(finding => finding.node.name -> finding.detail),
      Vector(
        "log.Log" ->
          ("Log.record(elapsed) is given milliseconds by Calls.first and nanoseconds by " +
            "Calls.second; keep one unit, or pass an Instant or a FiniteDuration")
      )
    )
  }

  test("parameters that keep or choose a unit, rescaled counts, and unknown units are left alone") {
    val found = findings(extract(Seq(
      "free/Free.scala" ->
        s"""package free
           |$Header
           |import java.util.concurrent.TimeUnit
           |import scala.concurrent.duration.*
           |object Free {
           |  def positive(value: Long): Long = math.max(value, 0L)
           |  def spanned(value: Long, unit: TimeUnit): FiniteDuration = FiniteDuration(value, unit)
           |  def seconds(value: Long): FiniteDuration = value.seconds
           |  def thousands(value: Long): Instant = Instant.ofEpochMilli(value * 1000L)
           |  def parsed(value: Long): Instant = Instant.ofEpochMilli(value)
           |  def printed(value: Long): String = value.toString
           |}
           |object Calls {
           |  def a(wait: FiniteDuration): Long = Free.positive(wait.toMillis)
           |  def b(wait: FiniteDuration): Long = Free.positive(wait.toNanos)
           |  def c(wait: FiniteDuration): FiniteDuration = Free.spanned(wait.toMillis, TimeUnit.MILLISECONDS)
           |  def d(wait: FiniteDuration): FiniteDuration = Free.spanned(wait.toNanos, TimeUnit.NANOSECONDS)
           |  def e(wait: FiniteDuration): FiniteDuration = Free.seconds(wait.toMillis / 1000)
           |  def f(wait: FiniteDuration): Instant = Free.thousands(wait.toSeconds)
           |  def g(wait: FiniteDuration, step: FiniteDuration): Instant =
           |    Free.parsed(wait.toNanos / step.toNanos)
           |  def h(at: Long): Instant = Free.parsed(at)
           |  def i(wait: FiniteDuration): String = Free.printed(wait.toMillis) + Free.printed(wait.toMillis)
           |  def j(a: FiniteDuration, b: FiniteDuration): Instant = Free.parsed(a.toMillis + b.toMicros)
           |}""".stripMargin
    )))
    assertEquals(found.map(_.detail), Vector.empty)
  }

  private def node(name: String) =
    Node(name, "m", Output.Scope.Main, "P.scala", line = 1, generated = false, exported = false, outer = None)

  test("parameters forwarded along paths that fork, rejoin, and loop are each read once") {
    def slot(name: String) = Dictionaries.Slot(name, 0)
    val diamonds           = (0 until 40).toVector.flatMap { step =>
      Vector("a", "b").flatMap(side => Vector(s"f$step" -> s"$side$step", s"$side$step" -> s"f${step + 1}"))
    }
    val forwards = (diamonds ++ Vector("a39" -> "f0", "x" -> "y", "y" -> "x"))
      .map((from, into) => TimeUnits.Reading.Forwards(slot(from), slot(into)))
    val model = TimeUnits.Model(
      Vector.empty,
      Vector("f0", "x").map(name => TimeUnits.Parameter(slot(name), "p.Calls", s"Calls.$name(at)", returned = false)),
      forwards :+ TimeUnits.Reading.Converts(slot("f40"), "milliseconds"),
      Vector("f0" -> "seconds", "x" -> "seconds", "x" -> "hours")
        .map((name, unit) =>
          TimeUnits.Pass(into = slot(name), count = Right(unit), caller = s"Calls.$unit", node = "p.Calls", line = 1)
        )
    )
    assertEquals(
      TimeUnits.findings(model, Map("p.Calls" -> node("p.Calls"))).map(_.detail).sorted,
      Vector(
        "Calls.seconds passes seconds to Calls.f0(at), which reads milliseconds; keep one unit, or pass an Instant " +
          "or a FiniteDuration",
        "Calls.x(at) is given hours by Calls.hours and seconds by Calls.seconds; keep one unit, or pass an Instant or " +
          "a FiniteDuration"
      )
    )
  }

  test("a field that any construction rescales holds no known unit, while a rescaled count without one changes none") {
    val found = findings(extract(Seq(
      "scaled/Scaled.scala" ->
        s"""package scaled
           |$Header
           |case class Pace(nextAt: Long)
           |case class Cooldown(endsAt: Long)
           |case class Both(at: Long)
           |case class Token(expires: Long)
           |object Scaled {
           |  def pace(wait: FiniteDuration): Pace         = Pace(wait.toMicros)
           |  def cooldown(wait: FiniteDuration): Cooldown = Cooldown(wait.toMillis / 1000)
           |  def exact(wait: FiniteDuration): Both        = Both(wait.toMillis)
           |  def rescaled(wait: FiniteDuration): Both     = Both(wait.toMillis / 1000)
           |  def token(seconds: Long): Token              = Token(Instant.now().toEpochMilli + seconds * 1000)
           |  def later(wait: FiniteDuration, spent: Long) = Token(wait.toMillis + spent / 1000)
           |  def both(at: Long): Both                     = Both(at)
           |  def expiring(at: Long): Token                = Token(at)
           |  def go(wait: FiniteDuration): (Both, Token)  = (both(wait.toNanos), expiring(wait.toNanos))
           |}""".stripMargin
    )))
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        "Pace.nextAt is a Long of microseconds, but the same package keeps Token.expires in milliseconds; keep one " +
          "unit, or store an Instant or a FiniteDuration",
        "Scaled.go passes nanoseconds to Scaled.expiring(at), which reads milliseconds; keep one unit, or pass an " +
          "Instant or a FiniteDuration",
        "Token.expires is a Long of milliseconds, but the same package keeps Pace.nextAt in microseconds; keep one " +
          "unit, or store an Instant or a FiniteDuration"
      )
    )
  }

  test("fields of one unit, other types, other packages, named units, and unknown units are left alone") {
    val found = findings(extract(Seq(
      "same/Same.scala" ->
        s"""package same
           |$Header
           |case class A(at: Long)
           |case class B(at: Long)
           |object Same {
           |  def a(wait: FiniteDuration): A = A(wait.toMillis)
           |  def b(now: Instant): B = B(now.toEpochMilli)
           |}""".stripMargin,
      "typed/Typed.scala" ->
        s"""package typed
           |$Header
           |case class A(at: Instant)
           |case class B(at: Long)
           |object Typed {
           |  def a(now: Instant): A = A(now)
           |  def b(wait: FiniteDuration): B = B(wait.toMillis)
           |}""".stripMargin,
      "left/Left.scala" ->
        s"""package left
           |$Header
           |case class A(at: Long)
           |object Left { def a(wait: FiniteDuration): A = A(wait.toMicros) }""".stripMargin,
      "right/Right.scala" ->
        s"""package right
           |$Header
           |case class B(at: Long)
           |object Right { def b(wait: FiniteDuration): B = B(wait.toMillis) }""".stripMargin,
      "named/Named.scala" ->
        s"""package named
           |$Header
           |case class Token(expiresAtEpochMillis: Long)
           |case class Pace(nextMicros: Long)
           |case class Plain(at: Long)
           |object Named {
           |  def token(now: Instant): Token = Token(now.toEpochMilli)
           |  def pace(wait: FiniteDuration): Pace = Pace(wait.toMicros)
           |  def plain(wait: FiniteDuration): Plain = Plain(wait.toSeconds)
           |}""".stripMargin,
      "unknown/Unknown.scala" ->
        s"""package unknown
           |$Header
           |case class Timer(startedAt: Long)
           |case class Both(at: Long)
           |case class Free(at: Long)
           |case class Fixed(at: Long)
           |case class Plain(at: Long)
           |object Unknown {
           |  def timer(): Timer = Timer(System.nanoTime())
           |  def both(a: FiniteDuration, b: FiniteDuration): Both = Both(a.toMillis + b.toMicros)
           |  def free(at: Long): Free = Free(at)
           |  def fixed(): Fixed = Fixed(0L)
           |  def plain(wait: FiniteDuration): Plain = Plain(wait.toSeconds)
           |}""".stripMargin,
      "quiet/Quiet.scala" ->
        s"""package quiet
           |$Header
           |@SuppressWarnings(Array("bonsai:mixed-time-units"))
           |case class Row(at: Long)
           |@SuppressWarnings(Array("bonsai:mixed-time-units"))
           |case class Other(at: Long)
           |object Quiet {
           |  def row(wait: FiniteDuration): Row = Row(wait.toMillis)
           |  def other(wait: FiniteDuration): Other = Other(wait.toMicros)
           |}""".stripMargin
    )))
    assertEquals(found.filterNot(finding => finding.suppressedBy(finding.suppressed)).map(_.detail), Vector.empty)
  }
}
