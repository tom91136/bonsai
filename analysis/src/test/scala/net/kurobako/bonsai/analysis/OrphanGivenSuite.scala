package net.kurobako.bonsai.analysis

import java.nio.file.Path
import net.kurobako.bonsai.testing.*

class OrphanGivenSuite extends AnalysisSuite {

  private val Message =
    "an instance outside the companions of its types must be imported and may differ between call " +
      "sites; for types the project does not own, suppress with `@SuppressWarnings(Array(\"bonsai:orphan-given\"))`"

  private def reported(result: Extraction.Result): Vector[Finding] =
    Report(
      Report.findings(result),
      result.graph.nodes,
      Report.Options(Set.empty, Set.empty, Set.empty, info = false)
    ).view.map(_.finding).filter(_.rule.id == "orphan-given").toVector

  private def marked(source: String): Vector[Int] =
    source.linesIterator.zipWithIndex.collect {
      case (line, index) if line.endsWith("// reported") => index + 1
    }.toVector

  private val Givens =
    """package fix
      |
      |object Placement {
      |  case class Celsius(value: Double)
      |  case class Kelvin(value: Double)
      |  object Celsius {
      |    given Ordering[Celsius]           = Ordering.by(_.value)
      |    given Conversion[Double, Celsius] = Celsius(_)
      |  }
      |
      |  object Instances {
      |    given Ordering[Celsius]           = Ordering.by(-_.value) // reported
      |    given Int                         = 42
      |    given Conversion[String, Celsius] = text => Celsius(text.toDouble)
      |    given (Celsius => String)         = _.value.toString
      |    given (Ordering[Celsius], Int)    = (Ordering.by(_.value), 1)
      |    given (Celsius =:= Celsius)       = summon
      |  }
      |
      |  object Bodies {
      |    given Ordering[Kelvin] with { // reported
      |      def compare(left: Kelvin, right: Kelvin): Int = left.value.compare(right.value)
      |    }
      |    given Conversion[String, Kelvin] with {
      |      def apply(text: String): Kelvin = Kelvin(text.toDouble)
      |    }
      |    given named: Equiv[Kelvin] = Equiv.universal // reported
      |    given parameterised[A]: Ordering[List[A]] with { // reported
      |      def compare(left: List[A], right: List[A]): Int = 0
      |    }
      |  }
      |
      |  sealed trait TextColumn
      |  final case class Text(value: String) extends TextColumn
      |  trait SqliteType[A]
      |  object SqliteType {
      |    def apply[A](): SqliteType[A] = new SqliteType[A] {}
      |  }
      |  object TextColumn {
      |    given [A <: TextColumn]: SqliteType[A] = SqliteType[A]()
      |  }
      |  object Resolved {
      |    val derived: SqliteType[Text] = summon[SqliteType[Text]]
      |  }
      |  object Elsewhere {
      |    given [A <: TextColumn]: SqliteType[A] = SqliteType[A]() // reported
      |  }
      |
      |  object Internal {
      |    private given Ordering[Vector[BigInt]] = Ordering.Implicits.seqOrdering[Vector, BigInt]
      |  }
      |
      |  class Holder {
      |    given Ordering[Kelvin] = Ordering.by(_.value)
      |  }
      |
      |  object Excused {
      |    @SuppressWarnings(Array("bonsai:orphan-given"))
      |    given Ordering[Kelvin] = Ordering.by(_.value)
      |  }
      |
      |  opaque type Id = String
      |  object Id {
      |    given Ordering[Id] = Ordering.String
      |  }
      |
      |  def local(): Int = {
      |    given Ordering[Celsius] = Ordering.by(_.value)
      |    List(Celsius(1)).sorted.size
      |  }
      |}
      |""".stripMargin

  private val TopLevel =
    """package fix
      |
      |case class Loose(value: Int)
      |
      |given Ordering[Loose] = Ordering.by(_.value) // reported
      |""".stripMargin

  test("public givens outside the companions of their types are reported") {
    val found                 = reported(extract(Seq("Placement.scala" -> Givens, "TopLevel.scala" -> TopLevel)))
    def lines(source: String) = found.filter(_.node.source.endsWith(source)).map(_.node.line).sorted

    assertEquals(lines("Placement.scala"), marked(Givens))
    assertEquals(lines("TopLevel.scala"), marked(TopLevel))
    assert(found.forall(finding => finding.level == Finding.Level.Warning && finding.rule.fatal), found.mkString("\n"))
    assert(found.exists(_.detail == s"Bodies.named: $Message"), found.mkString("\n"))
  }

  test("a given of a type that a refinement alone declares is read") {
    val source =
      """package fix
        |
        |trait Shape
        |
        |case class Side(length: Int)
        |
        |trait Codec[A]
        |
        |object Instances {
        |  given refined(using shape: Shape { type Edge }): Codec[shape.Edge] = new Codec[shape.Edge] {} // reported
        |  given Codec[Side] = new Codec[Side] {} // reported
        |}
        |""".stripMargin

    assertEquals(reported(extract(Seq("Shapes.scala" -> source))).map(_.node.line).sorted, marked(source))
  }

  private def contract(
      codecs: Seq[(String, String)],
      model: Seq[(String, String)],
      sources: Seq[(String, String)],
      external: Seq[(String, String)]
  ): Vector[String] =
    Scratch.using("bonsai-") { directory =>
      def module(name: String, files: Seq[(String, String)], extra: Vector[Path]) = {
        val classes = compile(directory.resolve(name), files, extra)
        Output(name, Output.Scope.Main, classes) ->
          files.map((file, _) => Output(name, Output.Scope.Main, directory.resolve(name).resolve(file)))
      }
      val library               = compile(directory.resolve("external"), external, Vector.empty)
      val (codec, codecSources) = module("codecs", codecs, Vector.empty)
      val (data, dataSources)   = module("model", model, Vector(codec.path))
      val (api, apiSources)     = module("contract", sources, Vector(codec.path, data.path, library))
      val outputs               = Vector(codec, data, api)
      val manifest              = Manifest(
        outputs,
        scoped(Map(
          "codecs"   -> classpath,
          "model"    -> (codec.path +: classpath),
          "contract" -> (Vector(codec.path, data.path, library) ++ classpath)
        )),
        Set.empty,
        sources = (codecSources ++ dataSources ++ apiSources).toVector,
        jdk = targetJdk
      )
      val result = Extraction.read(manifest).fold(errors => fail(errors.mkString("\n")), identity)
      assertEquals(result.problems, Vector.empty)
      reported(result).map(_.detail.takeWhile(_ != ':')).sorted
    }

  test("a given for a type whose module cannot see the type class is left alone") {
    val found = contract(
      codecs = Seq("Codec.scala" -> "package codecs\n\ntrait Codec[A]\n"),
      model = Seq("Payload.scala" -> "package model\n\ncase class Payload(value: Int)\n"),
      sources = Seq(
        "Schemas.scala" ->
          """package contract
            |
            |trait Schema[A]
            |
            |case class Local(value: Int)
            |
            |object Schemas {
            |  given Schema[model.Payload]                 = new Schema[model.Payload] {}
            |  given external: lib.Format[model.Payload]   = new lib.Format[model.Payload] {}
            |  given known: Ordering[model.Payload]        = Ordering.by(_.value)
            |  given seen: codecs.Codec[model.Payload]     = new codecs.Codec[model.Payload] {}
            |  given own: Schema[Local]                    = new Schema[Local] {}
            |  given mixed: Either[model.Payload, Local]   = Right(Local(1))
            |  given borrowed: Schema[String]              = new Schema[String] {}
            |}
            |""".stripMargin
      ),
      external = Seq("Format.scala" -> "package lib\n\ntrait Format[A]\n")
    )

    assertEquals(found, Vector("Schemas.borrowed", "Schemas.known", "Schemas.mixed", "Schemas.own", "Schemas.seen"))
  }
}
