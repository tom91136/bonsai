package net.kurobako.bonsai.plugin

import java.io.InputStream
import java.io.OutputStream
import java.nio.file.Files
import java.nio.file.Paths
import java.time.Duration
import java.time.Instant
import java.util.zip.ZipFile
import javax.tools.ToolProvider
import munit.FunSuite
import net.kurobako.bonsai.testing.*
import scala.jdk.CollectionConverters.*
import scala.jdk.StreamConverters.*
import scala.util.Using

class ForwardersSuite extends FunSuite {

  private def javaClasses(sources: (String, String)*): List[Array[Byte]] =
    Scratch.using("bonsai-forwarders-") { directory =>
      val files = sources.map { (name, source) =>
        val file = directory.resolve(s"$name.java")
        Files.writeString(file, source)
        file.toString
      }
      val compiler = Option(ToolProvider.getSystemJavaCompiler()).getOrElse(fail("the tests need a JDK"))
      val status   = compiler.run(
        InputStream.nullInputStream(),
        OutputStream.nullOutputStream(),
        OutputStream.nullOutputStream(),
        files*
      )
      assertEquals(status, 0)
      Using.resource(Files.list(directory)) { entries =>
        entries
          .toScala(List)
          .filter(file => file.getFileName.toString.endsWith(".class"))
          .map(file => Files.readAllBytes(file))
      }
    }

  private def target(owner: String, name: String, descriptor: String): Forwarders.Target =
    Forwarders.Target(owner, name, descriptor)

  test("a direct forwarder is found") {
    val classes = javaClasses(
      "Direct" ->
        """public class Direct {
          |  public static int parse(String text) { return Integer.parseInt(text); }
          |}""".stripMargin
    )
    val index = Forwarders.read(classes)
    assertEquals(
      index(target("java/lang/Integer", "parseInt", "(Ljava/lang/String;)I")),
      Set(Forwarders.Method("Direct", "parse", "(Ljava/lang/String;)I", isStatic = true, isPublic = true))
    )
  }

  test("a chained forwarder is found with the target at the end of its chain") {
    val classes = javaClasses(
      "Outer" ->
        """public class Outer {
          |  public static int largest(int a, int b) { return Middle.larger(a, b); }
          |}""".stripMargin,
      "Middle" ->
        """public class Middle {
          |  public static int larger(int a, int b) { return Inner.maxOf(a, b); }
          |}""".stripMargin,
      "Inner" ->
        """public class Inner {
          |  public static int maxOf(int a, int b) { return Math.max(a, b); }
          |}""".stripMargin
    )
    val index = Forwarders.read(classes)
    assertEquals(
      index(target("java/lang/Math", "max", "(II)I")).map(method => (method.owner, method.name)),
      Set(("Inner", "maxOf"), ("Middle", "larger"), ("Outer", "largest"))
    )
  }

  test("parameters loaded in another order are not forwarders") {
    val classes = javaClasses(
      "Order" ->
        """public class Order {
          |  public static int largest(int a, int b) { return Math.max(b, a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a parameter loaded twice is not a forwarder") {
    val classes = javaClasses(
      "Twice" ->
        """public class Twice {
          |  public static int larger(int a) { return Math.max(a, a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a parameter left out is not a forwarder") {
    val classes = javaClasses(
      "Missing" ->
        """public class Missing {
          |  public static int negate(int a, int b) { return Math.abs(a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a conversion between a load and the call is not a forwarder") {
    val classes = javaClasses(
      "Converted" ->
        """public class Converted {
          |  public static long widen(int a) { return Math.abs((long) a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a constant argument is not a forwarder") {
    val classes = javaClasses(
      "Constant" ->
        """public class Constant {
          |  public static int atLeastOne(int a) { return Math.max(a, 1); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a method with no parameters is not a forwarder") {
    val classes = javaClasses(
      "None" ->
        """public class None {
          |  public static double random() { return Math.random(); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("an instance method that loads this is not a forwarder") {
    val classes = javaClasses(
      "Instance" ->
        """public class Instance {
          |  public int larger(int a) { return Math.max(a, hashCode()); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  test("a call to a non-forwarder in the classes read is not a forwarder") {
    val classes = javaClasses(
      "Helper" ->
        """public class Helper {
          |  public static int doubled(int a) { return a * 2; }
          |}""".stripMargin,
      "Caller" ->
        """public class Caller {
          |  public static int call(int a) { return Helper.doubled(a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Set.empty[Forwarders.Target])
  }

  private lazy val libraryClasses: Vector[Array[Byte]] = {
    val location = Paths.get(scala.Predef.getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
    Using.resource(ZipFile(location.toFile)) { jar =>
      jar.entries.asScala
        .filter(entry => !entry.isDirectory && entry.getName.endsWith(".class"))
        .map(entry => Using.resource(jar.getInputStream(entry))(_.readAllBytes()))
        .toVector
    }
  }

  private lazy val libraryIndex: Forwarders.Index = Forwarders.read(libraryClasses)

  private val libraryVersion: String = scala.util.Properties.versionNumberString

  test("java.lang.Double.isFinite has the RichDouble extension as a forwarder") {
    val found = libraryIndex(target("java/lang/Double", "isFinite", "(D)Z"))
    assert(
      found.exists(method => method.owner == "scala/runtime/RichDouble$" && method.name == "isFinite$extension"),
      s"in $libraryVersion: $found"
    )
  }

  test("java.lang.Integer.parseInt of a string has the StringOps extension as a forwarder") {
    val found = libraryIndex(target("java/lang/Integer", "parseInt", "(Ljava/lang/String;)I"))
    assert(
      found.exists(method => method.owner == "scala/collection/StringOps$" && method.name == "toInt$extension"),
      s"in $libraryVersion: $found"
    )
  }

  test("java.lang.Math.max has the package function and the RichInt extension as forwarders") {
    val found = libraryIndex(target("java/lang/Math", "max", "(II)I"))
    assert(
      found.exists(method => method.owner == "scala/math/package$" && method.name == "max"),
      s"in $libraryVersion: $found"
    )
    assert(
      found.exists(method => method.owner == "scala/runtime/RichInt$" && method.name == "max$extension"),
      s"in $libraryVersion: $found"
    )
  }

  test("java.lang.Integer.parseInt of a string and a radix has no forwarder") {
    assertEquals(libraryIndex(target("java/lang/Integer", "parseInt", "(Ljava/lang/String;I)I")), Set.empty)
  }

  test("no forwarder of java.lang.Boolean.parseBoolean is named toBoolean$extension") {
    val found = libraryIndex(target("java/lang/Boolean", "parseBoolean", "(Ljava/lang/String;)Z"))
    assert(!found.exists(_.name == "toBoolean$extension"), s"in $libraryVersion: $found")
  }

  test("the library jar is read three times") {
    val started = Instant.now()
    val runs    = List.fill(3)(Forwarders.read(libraryClasses))
    val elapsed = Duration.between(started, Instant.now()).toMillis
    println(
      s"read ${libraryClasses.size} classes of $libraryVersion, ${runs.head.targets.size} targets, three runs in $elapsed ms"
    )
    assertEquals(runs.map(_.targets.size).distinct.size, 1)
  }
}
