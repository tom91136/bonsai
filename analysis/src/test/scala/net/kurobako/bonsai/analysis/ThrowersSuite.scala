package net.kurobako.bonsai.analysis

class ThrowersSuite extends AnalysisSuite {

  private def found(sources: (String, String)*): Vector[Finding] =
    Report.findings(extract(sources)).filter(_.rule.id == "caught-thrower")

  private val Profile =
    "Profile.scala" ->
      """package shop
        |
        |case class Profile(data: String) {
        |  def validate(): Profile = {
        |    require(data.nonEmpty, "data must not be empty")
        |    this
        |  }
        |}
        |""".stripMargin

  private val Parse =
    "Profiles.scala" ->
      """package shop
        |
        |import scala.util.control.NonFatal
        |
        |object Profiles {
        |  def parse(text: String): Either[String, Profile] =
        |    try Right(Profile(text).validate())
        |    catch { case NonFatal(error) => Left(error.getMessage) }
        |}
        |""".stripMargin

  test("a precondition that every production caller turns into a result is reported") {
    assertFinding(
      found(Profile, Parse),
      "caught-thrower",
      "Profile.validate",
      "IllegalArgumentException",
      "1 production call"
    )
  }

  test("a throwing helper reached through a private one is reported") {
    assertFinding(
      found(
        "Yaml.scala" ->
          """package shop
            |
            |object Yaml {
            |  private class Reader(text: String) {
            |    private def failure(): Nothing = throw new IllegalArgumentException("bad yaml")
            |    def document(): String = if (text.isEmpty) failure() else text
            |  }
            |  def parse(text: String): String = Reader(text).document()
            |}
            |""".stripMargin,
        "Loader.scala" ->
          """package shop
            |
            |object Loader {
            |  def load(text: String): Either[String, String] =
            |    try Right(Yaml.parse(text))
            |    catch { case error: IllegalArgumentException => Left(error.getMessage) }
            |}
            |""".stripMargin
      ),
      "caught-thrower",
      "Yaml.parse",
      "IllegalArgumentException",
      "1 production call"
    )
  }

  test("a caller that does not catch keeps the thrower silent") {
    assertNoFinding(
      found(
        Profile,
        Parse,
        "Use.scala" ->
          """package shop
            |
            |object Use {
            |  def load(text: String): String = Profile(text).validate().data
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("a method passed to a callback keeps it silent") {
    assertNoFinding(
      found(
        "Codec.scala" ->
          """package shop
            |
            |trait Builder {
            |  def bimap(read: String => String, write: String => Int): Builder
            |}
            |
            |object Codec {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def install(builder: Builder): Builder = builder.bimap(_.toString, Codec.parse)
            |  def installPlaceholder(builder: Builder): Builder = builder.bimap(_.toString, Codec.parse(_))
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("a handler of another exception does not count") {
    assertNoFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Either[String, Int] =
            |    try Right(parse(text)) catch { case error: NumberFormatException => Left(error.getMessage) }
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("a handler that rethrows does not count") {
    assertNoFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Either[String, Int] =
            |    try Right(parse(text)) catch { case error: IllegalArgumentException => throw error }
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("a handler that returns no value without logging does not count") {
    assertNoFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Unit =
            |    try println(parse(text)) catch { case _: IllegalArgumentException => () }
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("a handler that logs a default counts") {
    assertFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Int =
            |    try parse(text) catch { case error: IllegalArgumentException => Console.err.println(error); 0 }
            |}
            |""".stripMargin
      ),
      "caught-thrower",
      "Number.parse",
      "IllegalArgumentException"
    )
  }

  test("a Try whose failure the caller turns into an Either counts") {
    assertFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |import scala.util.Try
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Either[String, Int] =
            |    Try(parse(text)).toEither.left.map(_.getMessage)
            |}
            |""".stripMargin
      ),
      "caught-thrower",
      "Number.parse",
      "IllegalArgumentException"
    )
  }

  test("a Try the caller keeps as a Try does not count") {
    assertNoFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |import scala.util.Try
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Try[Int] = Try(parse(text))
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }

  test("test callers do not count as production") {
    assertNoFinding(
      found("Number.scala" ->
        """package shop
          |
          |object Number {
          |  def parse(text: String): Int =
          |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
          |}
          |""".stripMargin)
    )(_.rule.id == "caught-thrower")
    val checked = extract(
      Seq("Number.scala" ->
        """package shop
          |
          |object Number {
          |  def parse(text: String): Int =
          |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
          |}
          |""".stripMargin),
      test = Seq("NumberSuite.scala" ->
        """package shop
          |
          |object NumberSuite {
          |  def check(text: String): Either[String, Int] =
          |    try Right(Number.parse(text)) catch { case error: IllegalArgumentException => Left(error.getMessage) }
          |}
          |""".stripMargin)
    )
    assertNoFinding(Report.findings(checked).filter(_.rule.id == "caught-thrower"))(_.rule.id == "caught-thrower")
  }

  test("an exported method of a library is not judged by the callers in its own build") {
    val result = extract(
      Seq(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Int =
            |    if (text.nonEmpty) text.length else throw new IllegalArgumentException(text)
            |  def read(text: String): Either[String, Int] =
            |    try Right(parse(text)) catch { case error: IllegalArgumentException => Left(error.getMessage) }
            |}
            |""".stripMargin
      ),
      libraries = Set("m")
    )
    assertNoFinding(Report.findings(result).filter(_.rule.id == "caught-thrower"))(_.rule.id == "caught-thrower")
  }

  test("a method that returns its failure as a value is not reported") {
    assertNoFinding(
      found(
        "Number.scala" ->
          """package shop
            |
            |object Number {
            |  def parse(text: String): Either[String, Int] =
            |    if (text.nonEmpty) Right(text.length) else Left("empty")
            |  def read(text: String): Either[String, Int] = parse(text)
            |}
            |""".stripMargin
      )
    )(_.rule.id == "caught-thrower")
  }
}
