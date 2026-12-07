package net.kurobako.bonsai.analysis

class TypeTestsSuite extends AnalysisSuite {
  private def findings(main: Seq[(String, String)]): Vector[Finding] =
    Report.findings(extract(main)).filter(_.rule.id == "impossible-type-test")

  private val Values =
    "Values.scala" ->
      """package pixiv
        |
        |sealed trait NamedValue {
        |  def value: String
        |}
        |
        |enum Filter(val value: String) extends NamedValue {
        |  case ForIos extends Filter("for_ios")
        |  case Raw(name: String) extends Filter(name)
        |}
        |
        |enum ArtworkKind(val value: String) {
        |  case Illust extends ArtworkKind("illust")
        |  case Raw(name: String) extends ArtworkKind(name)
        |}
        |
        |sealed trait Text {
        |  def stored: String
        |}
        |
        |case class WorkKind(name: String) extends Text {
        |  def stored: String = name
        |}
        |
        |final class Stamp(val millis: Long)""".stripMargin

  private val Rows =
    "Rows.scala" ->
      """package pixiv
        |
        |case class UserRow(id: Long, name: Option[String], at: Stamp)
        |
        |case class WorkRow(id: Long, kind: Option[Text], at: Stamp)""".stripMargin

  private val Database =
    "Database.scala" ->
      """package pixiv
        |
        |object Database {
        |  private def bound(value: Any): Any = value match {
        |    case option: Option[?] => option.map(bound(_)).orNull
        |    case text: Text        => text.stored
        |    case named: NamedValue => named.value
        |    case kind: ArtworkKind => kind.value
        |    case at: Stamp         => at.millis
        |    case other             => other
        |  }
        |
        |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
        |
        |  def upsert(row: Product): Unit = values(row): Unit
        |
        |  def merge(row: Product): Unit = values(row): Unit
        |}""".stripMargin

  private val Archive =
    "Archive.scala" ->
      """package pixiv
        |
        |object Archive {
        |  def saveUser(row: UserRow): Unit = Database.merge(row)
        |
        |  def saveWork(row: WorkRow): Unit = Database.upsert(row)
        |
        |  def saveUsers(rows: Vector[UserRow]): Unit = rows.foreach(row => Database.upsert(row))
        |}""".stripMargin

  test("a type test no field of the rows passed can satisfy") {
    val found = findings(Seq(Values, Rows, Database, Archive))
    assertEquals(found.size, 2)
    assertFinding(found, "impossible-type-test", "Database.bound(value)", "NamedValue", "never matches")
    assertFinding(found, "impossible-type-test", "Database.bound(value)", "ArtworkKind", "never matches")
  }

  private val Types =
    "Types.scala" ->
      """package sample
        |
        |sealed trait Mark {
        |  def value: String
        |}
        |
        |enum SealedMark(val value: String) extends Mark {
        |  case Only extends SealedMark("only")
        |  case Raw(name: String) extends SealedMark(name)
        |}
        |
        |enum Kind(val value: String) {
        |  case One extends Kind("one")
        |  case Tagged extends Kind("tagged") with Loose
        |  case Raw(name: String) extends Kind(name)
        |}
        |
        |trait Loose
        |
        |sealed trait Half
        |class Unfinished extends Half
        |final class Tight extends Half
        |
        |final class Stamp(val millis: Long)""".stripMargin

  private def world(row: String, cases: String*): Seq[(String, String)] = Seq(
    Types,
    "Rows.scala" -> s"""package sample
                       |
                       |case class Row($row)""".stripMargin,
    "Database.scala" ->
      s"""package sample
         |
         |object Database {
         |  private def bound(value: Any): Any = value match {
         |    case option: Option[?] => option.map(bound(_)).orNull
         |${cases.map(value => s"    case $value").mkString("\n")}
         |    case other => other
         |  }
         |
         |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
         |
         |  def merge(row: Product): Unit = values(row): Unit
         |}""".stripMargin,
    "Archive.scala" -> """package sample
                         |
                         |object Archive {
                         |  def save(row: Row): Unit = Database.merge(row)
                         |}""".stripMargin
  )

  test("a type test on a row whose fields include the tested type") {
    val found = findings(
      world(
        "id: Long, mark: Option[Mark], kind: Option[Kind]",
        "mark: Mark => mark.value",
        "kind: Kind => kind.value"
      )
    )
    assertEquals(found, Vector.empty)
  }

  test("a type test on a field typed Any") {
    val found = findings(world("id: Long, payload: Any", "kind: Kind => kind.value"))
    assertEquals(found, Vector.empty)
  }

  test("a type test on a hierarchy that is not closed") {
    val found = findings(world("id: Long", "loose: Loose => loose", "half: Half => half"))
    assertEquals(found, Vector.empty)
  }

  test("a type test on an enum case that also extends a field's type") {
    val found = findings(world("id: Long, loose: Loose", "kind: Kind => kind.value"))
    assertEquals(found, Vector.empty)
  }

  test("a type test on a generic type") {
    val found = findings(world("id: Long", "texts: Vector[?] => texts.size"))
    assertEquals(found, Vector.empty)
  }

  test("a type test on a boxed primitive") {
    val found = findings(world(
      "id: Int, boxed: java.lang.Integer",
      "boxed: java.lang.Integer => boxed",
      "primitive: Int => primitive"
    ))
    assertEquals(found, Vector.empty)
  }

  test("a type test on a value projected from a field") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long, text: String)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  private def bound(value: Any): Any = value match {
          |    case text: String => text.foreach(bound(_)); text
          |    case char: Char   => char
          |    case other        => other
          |  }
          |
          |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
          |
          |  def merge(row: Product): Unit = values(row): Unit
          |}""".stripMargin,
      "Archive.scala" -> """package sample
                           |
                           |object Archive {
                           |  def save(row: Row): Unit = Database.merge(row)
                           |}""".stripMargin
    ))
    assertEquals(found, Vector.empty)
  }

  test("a type test reached through productElement") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  private def bound(value: Any): Any = value match {
          |    case kind: Kind => kind.value
          |    case other      => other
          |  }
          |
          |  private def first(row: Product): Any = bound(row.productElement(0))
          |
          |  def merge(row: Product): Unit = first(row): Unit
          |}""".stripMargin,
      "Archive.scala" -> """package sample
                           |
                           |object Archive {
                           |  def save(row: Row): Unit = Database.merge(row)
                           |}""".stripMargin
    ))
    assertEquals(found.size, 1)
    assertFinding(found, "impossible-type-test", "Database.bound(value)", "Kind", "never matches")
  }

  test("a method that also takes a value the analysis cannot follow") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  private def bound(value: Any): Any = value match {
          |    case kind: Kind => kind.value
          |    case other      => other
          |  }
          |
          |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
          |
          |  def inspect(value: Any): Any = bound(value)
          |
          |  def merge(row: Product): Unit = values(row): Unit
          |}""".stripMargin,
      "Archive.scala" -> """package sample
                           |
                           |object Archive {
                           |  def save(row: Row): Unit = Database.merge(row)
                           |}""".stripMargin
    ))
    assertEquals(found, Vector.empty)
  }

  test("a product parameter whose rows the analysis cannot name") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  private def bound(value: Any): Any = value match {
          |    case kind: Kind => kind.value
          |    case other      => other
          |  }
          |
          |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
          |
          |  def merge(row: Product): Unit = values(row): Unit
          |}""".stripMargin,
      "Archive.scala" ->
        """package sample
          |
          |object Archive {
          |  def save(row: Product): Unit = Database.merge(row)
          |
          |  def store(row: Product): Unit = save(row)
          |}""".stripMargin
    ))
    assertEquals(found, Vector.empty)
  }

  test("a helper that is not private") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  def bound(value: Any): Any = value match {
          |    case kind: Kind => kind.value
          |    case other      => other
          |  }
          |
          |  private def values(row: Product): Seq[Any] = row.productIterator.map(bound(_)).toVector
          |
          |  def merge(row: Product): Unit = values(row): Unit
          |}""".stripMargin,
      "Archive.scala" -> """package sample
                           |
                           |object Archive {
                           |  def save(row: Row): Unit = Database.merge(row)
                           |}""".stripMargin
    ))
    assertEquals(found, Vector.empty)
  }

  test("a helper whose parameter is not Any") {
    val found = findings(Seq(
      Types,
      "Rows.scala" -> """package sample
                        |
                        |case class Row(id: Long)""".stripMargin,
      "Database.scala" ->
        """package sample
          |
          |object Database {
          |  private def bound(value: Product): Any = value match {
          |    case kind: Kind => kind.value
          |    case other      => other
          |  }
          |
          |  def merge(row: Product): Unit = bound(row): Unit
          |}""".stripMargin,
      "Archive.scala" -> """package sample
                           |
                           |object Archive {
                           |  def save(row: Row): Unit = Database.merge(row)
                           |}""".stripMargin
    ))
    assertEquals(found, Vector.empty)
  }
}
