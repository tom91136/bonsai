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
