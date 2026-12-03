package net.kurobako.bonsai.analysis

class AffixesSuite extends AnalysisSuite {
  private def findings(result: Extraction.Result): Vector[Finding] =
    Affixes.findings(result.affixes, result.graph.nodes)

  private def stripped(caller: String, end: String, literal: String, method: String) =
    s"""$caller strips the $end "$literal" that $method adds; the literal lives in both places, so share a member """ +
      "that gives the text without it"

  test("a literal a method adds to an end of its result and a caller strips again is reported") {
    val found = findings(extract(Seq(
      "Colour.scala" ->
        """enum Colour {
          |  case Red, Green, Blue
          |
          |  def icon: String = s"icons/$toString.svg"
          |}
          |object Paths {
          |  final val Root = "assets/"
          |  def joined(name: String): String = "dir/" + name + "/index"
          |  def rooted(name: String): String = Root + name
          |  def branched(name: String, short: Boolean): String =
          |    if (short) "to/" + name
          |    else name match {
          |      case "" => throw IllegalArgumentException(name)
          |      case _  => s"to/$name/long"
          |    }
          |}""".stripMargin,
      "Files.scala" ->
        """object Files {
          |  def fileName(colour: Colour): String = colour.icon.stripPrefix("icons/")
          |  def bare(colour: Colour): String = colour.icon.stripSuffix(".svg")
          |  def directory(name: String): String = Paths.joined(name).stripPrefix("dir/")
          |  def page(name: String): String = Paths.joined(name).stripSuffix("/index")
          |  def asset(name: String): String = Paths.rooted(name).stripPrefix(Paths.Root)
          |  def target(name: String): String = Paths.branched(name, true).stripPrefix("to/")
          |}""".stripMargin
    )))
    assertEquals(
      found.map(_.detail).sorted,
      Vector(
        stripped("Files.asset", "prefix", "assets/", "Paths.rooted"),
        stripped("Files.bare", "suffix", ".svg", "Colour.icon"),
        stripped("Files.directory", "prefix", "dir/", "Paths.joined"),
        stripped("Files.fileName", "prefix", "icons/", "Colour.icon"),
        stripped("Files.page", "suffix", "/index", "Paths.joined"),
        stripped("Files.target", "prefix", "to/", "Paths.branched")
      )
    )
    assert(found.forall(finding =>
      finding.rule == Finding.Rule.StrippedAffix && finding.level == Finding.Level.Warning
    ))
    assertEquals(found.find(_.detail.startsWith("Files.bare")).map(_.node.line), Some(3))
  }

  test("a strip of text the method does not always add at that end is not reported") {
    val found = findings(extract(Seq(
      "Paths.scala" ->
        """class Base { def name(value: String): String = "base/" + value }
          |class Derived extends Base { override def name(value: String): String = value }
          |object Paths {
          |  def nested(value: String): String = s"icons/set/$value"
          |  def sometimes(value: String): String = if (value.isEmpty) value else "icons/" + value
          |  def early(value: String): String = {
          |    if (value.isEmpty) return value
          |    "icons/" + value
          |  }
          |  def trimmed(value: String): String = ("icons/" + value).trim
          |  def plain: String = "icons/"
          |  val held: String = "icons/" + plain
          |  def suppressed(value: String): String = "icons/" + value
          |}""".stripMargin,
      "Files.scala" ->
        """object Files {
          |  def other(base: Base): String = base.name("a").stripPrefix("base/")
          |  def partial: String = Paths.nested("a").stripPrefix("icons/")
          |  def wrongEnd: String = Paths.nested("a").stripSuffix("icons/set/")
          |  def mixed: String = Paths.sometimes("a").stripPrefix("icons/")
          |  def returned: String = Paths.early("a").stripPrefix("icons/")
          |  def after: String = Paths.trimmed("a").stripPrefix("icons/")
          |  def constant: String = Paths.plain.stripPrefix("icons/")
          |  def value: String = Paths.held.stripPrefix("icons/")
          |  def chained: String = Paths.nested("a").trim.stripPrefix("icons/set/")
          |  def foreign(value: Int): String = value.toString.stripPrefix("1")
          |  @SuppressWarnings(Array("bonsai:stripped-affix"))
          |  def kept: String = Paths.suppressed("a").stripPrefix("icons/")
          |}""".stripMargin
    )))
    assertEquals(found.filterNot(finding => finding.suppressedBy(finding.suppressed)), Vector.empty[Finding])
  }

  test("a method another build may override is left alone, and a strip in a test is information") {
    val library = findings(extract(
      Seq(
        "Paths.scala" ->
          """package lib
            |class Paths {
            |  def open(value: String): String = "open/" + value
            |  final def closed(value: String): String = "closed/" + value
            |}
            |enum Colour {
            |  case Red
            |  def icon: String = "icons/" + toString
            |}
            |object Files {
            |  def first(paths: Paths): String = paths.open("a").stripPrefix("open/")
            |  def second(paths: Paths): String = paths.closed("a").stripPrefix("closed/")
            |  def third: String = Colour.Red.icon.stripPrefix("icons/")
            |}""".stripMargin
      ),
      libraries = Set("m")
    ))
    assertEquals(
      library.map(_.detail).sorted,
      Vector(
        stripped("Files.second", "prefix", "closed/", "Paths.closed"),
        stripped("Files.third", "prefix", "icons/", "Colour.icon")
      )
    )
    val tested = findings(extract(
      Seq("Paths.scala" -> """object Paths { def icon(value: String): String = "icons/" + value }"""),
      Seq(
        "PathsCheck.scala" -> """object PathsCheck { def name: String = Paths.icon("a").stripPrefix("icons/") }"""
      )
    ))
    assertFinding(tested, "stripped-affix", "PathsCheck.name")(using Finding.Level.Info)
  }
}
