package net.kurobako.bonsai.analysis

class ValidatorsSuite extends AnalysisSuite {
  private def findings(sources: (String, String)*): Vector[Finding] = {
    val result = extract(sources)
    Validators.findings(result.designs, result.purity, result.graph.nodes)
  }

  private def details(found: Vector[Finding]): Vector[String] = {
    assert(found.forall(_.rule == Finding.Rule.IdentityValidator))
    found.map(_.detail).sorted
  }

  test("a zero-parameter method that checks its instance and returns this is reported") {
    val found = findings(
      "Profile.scala" ->
        """case class ServerSettings(host: String, port: Int)
          |case class Profile(data: String, server: Option[ServerSettings] = None) {
          |  def validate(): Profile = {
          |    require(data.nonEmpty, "data must not be empty")
          |    validateServer()
          |    server.foreach(validatePort(_))
          |    this
          |  }
          |  private def validateServer(): Unit = require(server.forall(_.host.nonEmpty), "host must not be empty")
          |  private def validatePort(settings: ServerSettings): Unit = require(settings.port > 0, "port must be positive")
          |}""".stripMargin,
      "Window.scala" ->
        """class Window(val low: Int, val high: Int) {
          |  def check(): Window = {
          |    if (low > high) throw new IllegalArgumentException("low is above high")
          |    this
          |  }
          |}""".stripMargin
    )
    assertEquals(
      details(found),
      Vector(
        "Profile.validate checks the instance and returns this, which adds nothing to the call; " +
          "return Unit, or a distinct type that only a checked value has",
        "Window.check checks the instance and returns this, which adds nothing to the call; " +
          "return Unit, or a distinct type that only a checked value has"
      )
    )
    assert(found.forall(_.level == Finding.Level.Warning))
  }

  test("builders, mutators, copies, other results, hidden constructors and methods without checks are left alone") {
    val found = findings(
      "Builder.scala" ->
        """class Builder {
          |  private var name = ""
          |  private var open = true
          |  def named(value: String): Builder = {
          |    require(value.nonEmpty)
          |    name = value
          |    this
          |  }
          |  def seal(): Builder = {
          |    require(open, "already sealed")
          |    open = false
          |    this
          |  }
          |}""".stripMargin,
      "Registry.scala" ->
        """import scala.collection.mutable
          |class Registry {
          |  private val names = mutable.ListBuffer.empty[String]
          |  def add(name: String): Unit = names += name
          |  def settle(): Registry = {
          |    require(names.nonEmpty, "no names")
          |    names.clear()
          |    this
          |  }
          |}""".stripMargin,
      "Copies.scala" ->
        """case class Trimmed(text: String) {
          |  def checked(): Trimmed = {
          |    require(text.nonEmpty)
          |    copy(text = text.trim)
          |  }
          |  def fallback(): Trimmed =
          |    if (text.isEmpty) Trimmed("none")
          |    else {
          |      require(text.length < 9)
          |      this
          |    }
          |  def verdict(): Either[String, Trimmed] = Either.cond(text.nonEmpty, this, "empty")
          |  def confirm(): Unit = require(text.nonEmpty)
          |  def self(): Trimmed = this
          |  def early(): Trimmed = {
          |    if (text.isEmpty) return Trimmed("none")
          |    require(text.length < 9)
          |    this
          |  }
          |}""".stripMargin,
      "Hidden.scala" ->
        """class Hidden private (val count: Int) {
          |  def check(): Hidden = {
          |    require(count > 0)
          |    this
          |  }
          |}
          |object Hidden { def of(count: Int): Hidden = new Hidden(count) }
          |trait Shape {
          |  def sides: Int
          |  def check(): Shape = {
          |    require(sides > 2)
          |    this
          |  }
          |}
          |abstract class Base(val size: Int) {
          |  def check(): Base = {
          |    require(size > 0)
          |    this
          |  }
          |}
          |private class Local(val size: Int) {
          |  def check(): Local = {
          |    require(size > 0)
          |    this
          |  }
          |}""".stripMargin,
      "Contract.scala" ->
        """trait Checked { def check(): Checked }
          |class Order(val quantity: Int) extends Checked {
          |  override def check(): Order = {
          |    require(quantity > 0)
          |    this
          |  }
          |}""".stripMargin
    )
    assertEquals(details(found), Vector.empty)
  }
}
