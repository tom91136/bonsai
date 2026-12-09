package net.kurobako.bonsai.analysis

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path
import net.kurobako.bonsai.testing.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class ProblemsSuite extends AnalysisSuite {
  override def munitTimeout: scala.concurrent.duration.Duration = Timeout(scala.concurrent.duration.Duration(2, "min"))

  private case class Ran(status: Int, out: String, err: String) {
    def problems: Vector[String] = err.linesIterator.filter(_.startsWith("problem: ")).toVector

    def strictNotes: Vector[String] =
      err.linesIterator.filter(_.startsWith("bonsai: analysis findings that fail in strict mode")).toVector

    def errors: Int = out.linesIterator.count(_.startsWith("error\t"))
  }

  private val compiled: Path = compile(
    Scratch.directory("bonsai-problems-"),
    Seq("Main.scala" -> "object Main { def main(args: Array[String]): Unit = println(1) }"),
    Vector.empty
  )

  private val withDead: Path = compile(
    Scratch.directory("bonsai-problems-"),
    Seq(
      "Main.scala" -> "object Main { def main(args: Array[String]): Unit = println(1) }",
      "Dead.scala" -> "class Dead { def spare: Int = 1 }"
    ),
    Vector.empty
  )

  private def copy(from: Path, to: Path): Unit =
    Using.resource(Files.walk(from))(_.toList.asScala.foreach { path =>
      val target = to.resolve(from.relativize(path).toString)
      if (Files.isDirectory(path)) Files.createDirectories(target) else Files.copy(path, target): Unit
    })

  private class Fixture(extra: Path => Seq[String], source: Path = compiled) {
    val dir: Path      = Scratch.directory("bonsai-problems-run-")
    val classes: Path  = Files.createDirectories(dir.resolve("classes"))
    val manifest: Path = Files.createDirectories(dir.resolve("target/bonsai")).resolve("manifest.tsv")

    copy(source, classes)
    Files.writeString(
      manifest,
      (Seq(s"output\tm\tmain\t$classes", s"jdk\t${targetJdk.get}", s"root\t$dir") ++
        classpath.filter(Files.isRegularFile(_)).map(jar => s"classpath\tm\tmain\t$jar") ++ extra(dir)).mkString(
        "",
        "\n",
        "\n"
      )
    )

    def run(mode: String, more: String*): Ran = {
      val out    = ByteArrayOutputStream()
      val err    = ByteArrayOutputStream()
      val status = Console.withOut(out)(Console.withErr(err)(CLI.run(
        List("--manifest", manifest.toString, "--parallelism", "4", "--mode", mode) ++ more
      )))
      Ran(status, out.toString(UTF_8), err.toString(UTF_8))
    }
  }

  private def unreadableModel = Fixture(dir => Seq(s"model\tm\tmain\t${dir.resolve("missing.tsv")}"))

  private def brokenClass = Fixture { dir =>
    val bytes = Files.readAllBytes(compiled.resolve("Main.class"))
    bytes(7) = 99
    Files.write(dir.resolve("classes/Broken.class"), bytes): Unit
    Nil
  }

  test("a build with nothing wrong passes in both modes") {
    val f = Fixture(_ => Nil)
    assertEquals(f.run("relaxed").status, 0)
    assertEquals(f.run("strict", "--parallelism", "3").status, 0)
  }

  test("the strict mode fails on a Java model that cannot be read, and the relaxed mode prints it and passes") {
    val f       = unreadableModel
    val relaxed = f.run("relaxed")
    assertEquals(relaxed.status, 0)
    assert(relaxed.problems.exists(_.contains("missing.tsv could not be read")), relaxed.err)
    val strict = f.run("strict")
    assertEquals(strict.status, 1)
    assert(strict.problems.exists(_.contains("missing.tsv could not be read")), strict.err)
  }

  test("the strict mode fails on a class file of the build that cannot be read") {
    val f = brokenClass
    assertEquals(f.run("relaxed").status, 0)
    val strict = f.run("strict")
    assertEquals(strict.status, 1)
    assert(strict.problems.exists(_.startsWith("problem: class file Broken could not be read")), strict.err)
  }

  test("a build read in one run prints its banner and its problems and nothing else") {
    val f      = brokenClass
    val rules  = Finding.Rule.values.size
    val banner = s"bonsai: relaxed mode, ${rules - 1} of $rules analysis rules active"
    val run    = f.run("relaxed", "--nesting", "--disable", "unused-member")
    assertEquals(run.problems.size, 1)
    assertEquals(run.err.linesIterator.toSeq, banner +: run.problems)
    assert(run.problems.head.startsWith("problem: class file Broken could not be read"), run.err)
  }

  test("the run names its mode and the analysis rules it applies") {
    val f       = Fixture(_ => Nil)
    val rules   = Finding.Rule.values.size
    val default = s"bonsai: strict mode, ${rules - 1} of $rules analysis rules active"
    val plain   = f.run("strict")
    assert(plain.err.linesIterator.contains(default), plain.err)
    val nesting = s"bonsai: relaxed mode, ${rules - 1} of $rules analysis rules active"
    val opted   = f.run("relaxed", "--nesting", "--disable", "unused-member")
    assert(opted.err.linesIterator.contains(nesting), opted.err)
  }

  test("a report reused for the strict mode still fails on the problems it held") {
    val f     = unreadableModel
    val first = f.run("strict")
    val again = f.run("strict")
    assert(again.err.linesIterator.contains(Reuse.Marker), again.err)
    assertEquals((first.status, again.status), (1, 1))
    assertEquals(again.problems, first.problems)
  }

  test("notes do not fail the strict mode, and records that hold no problem are not problems") {
    assert(Reuse.Record(Vector("note: could not read library bodies of a.B in c.jar"), Vector.empty).problems.isEmpty)
    assert(Reuse.Record(Vector("purity: 3 pure"), Vector.empty).problems.isEmpty)
    assertEquals(Reuse.Record(Vector("note: x", "problem: y"), Vector.empty).problems, Vector("problem: y"))
  }

  test("the relaxed mode counts the findings the strict mode fails on, and the strict mode prints no count") {
    val f       = Fixture(_ => Nil, withDead)
    val relaxed = f.run("relaxed")
    val strict  = f.run("strict")
    assertEquals(relaxed.status, 0)
    assertEquals(strict.status, 1)
    assert(strict.errors > 0, strict.out)
    assertEquals(relaxed.strictNotes, Vector(s"bonsai: analysis findings that fail in strict mode: ${strict.errors}"))
    assertEquals(strict.strictNotes, Vector.empty)
  }

  test("the count of a reused report is kept, and a build that strict mode passes prints none") {
    val f     = Fixture(_ => Nil, withDead)
    val first = f.run("relaxed")
    val again = f.run("relaxed")
    assertEquals(first.strictNotes.size, 1)
    assert(again.err.linesIterator.contains(Reuse.Marker), again.err)
    assertEquals(again.strictNotes, first.strictNotes)
    assertEquals(Fixture(_ => Nil).run("relaxed").strictNotes, Vector.empty)
  }

  test("a finding the baseline holds back is not counted") {
    val f        = Fixture(_ => Nil, withDead)
    val baseline = f.dir.resolve("baseline.tsv")
    assertEquals(f.run("relaxed", "--write-baseline", baseline.toString).status, 0)
    assertEquals(f.run("relaxed").strictNotes.size, 1)
    val held = f.run("relaxed", "--baseline", baseline.toString)
    assertEquals(held.strictNotes, Vector.empty)
    assertEquals(f.run("strict", "--baseline", baseline.toString).status, 0)
  }
}
