package net.kurobako.bonsai.plugin

import java.io.InputStream
import java.io.OutputStream
import java.nio.file.Files
import java.nio.file.Paths
import java.time.Duration
import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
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
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("a parameter loaded twice is not a forwarder") {
    val classes = javaClasses(
      "Twice" ->
        """public class Twice {
          |  public static int larger(int a) { return Math.max(a, a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("a parameter left out is not a forwarder") {
    val classes = javaClasses(
      "Missing" ->
        """public class Missing {
          |  public static int negate(int a, int b) { return Math.abs(a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("a conversion between a load and the call is not a forwarder") {
    val classes = javaClasses(
      "Converted" ->
        """public class Converted {
          |  public static long widen(int a) { return Math.abs((long) a); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("a constant argument is not a forwarder") {
    val classes = javaClasses(
      "Constant" ->
        """public class Constant {
          |  public static int atLeastOne(int a) { return Math.max(a, 1); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("a method with no parameters is not a forwarder") {
    val classes = javaClasses(
      "None" ->
        """public class None {
          |  public static double random() { return Math.random(); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
  }

  test("an instance method that loads this is not a forwarder") {
    val classes = javaClasses(
      "Instance" ->
        """public class Instance {
          |  public int larger(int a) { return Math.max(a, hashCode()); }
          |}""".stripMargin
    )
    assertEquals(Forwarders.read(classes).targets, Map.empty)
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
    assertEquals(Forwarders.read(classes).targets, Map.empty)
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

  private def run(source: String, options: String*): (List[String], List[String], String) =
    Compilations.run(Seq(Compilations.Source("Forwarded.scala", source)), options) { (result, directory) =>
      (
        result.allErrors.map(_.message).toList,
        result.allWarnings.map(_.message).toList,
        Files.readString(directory.resolve("Forwarded.scala"))
      )
    }

  private def found(source: String, options: String*): List[String] = {
    val (errors, warnings, _) = run(source, options*)
    assertEquals(errors, Nil)
    warnings.collect {
      case message if message.endsWith("[bonsai:forwarded-static]") =>
        message.stripSuffix(" [bonsai:forwarded-static]")
    }
  }

  private def rewritten(source: String, options: String*): String = {
    val (errors, _, content) = run(source, ("-rewrite" +: options)*)
    assertEquals(errors, Nil)
    content
  }

  private def assertRewritten(source: String, expected: String): Unit = {
    assertEquals(found(source).size, 1, source)
    val result = rewritten(source)
    assertEquals(result, expected)
    assertEquals(found(result), Nil, result)
  }

  test("a forwarder that stands in for the method around the call is not suggested") {
    assertRewritten(
      """class RichInt(val x: Int) {
        |  def min(that: Int): Int = java.lang.Math.min(x, that)
        |}""".stripMargin,
      """class RichInt(val x: Int) {
        |  def min(that: Int): Int = math.min(x, that)
        |}""".stripMargin
    )
  }

  test("a forwarder is still suggested where it does not stand in for the method around it") {
    val source = """class RichInt(val x: Int) {
                   |  def smaller(that: Int): Int = java.lang.Math.min(x, that)
                   |}
                   |object Unrelated {
                   |  def min(a: Int, b: Int): Int = java.lang.Math.min(a, b)
                   |}""".stripMargin
    assertEquals(
      found(source),
      List(
        "java.lang.Math.min is all that min of the standard library calls; write x.min(that)",
        "java.lang.Math.min is all that min of the standard library calls; write a.min(b)"
      ).sorted
    )
  }

  test("a receiver form on a field of an unrelated class is still suggested") {
    assertRewritten(
      """class Wrapper(val x: Int) {
        |  def min(that: Int): Int = java.lang.Math.min(x, that)
        |}""".stripMargin,
      """class Wrapper(val x: Int) {
        |  def min(that: Int): Int = x.min(that)
        |}""".stripMargin
    )
  }

  test("a static call with a receiver forwarder is reported and rewritten") {
    assertRewritten(
      """object Lints {
        |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
        |}""".stripMargin,
      """object Lints {
        |  def check(value: Double): Boolean = value.isFinite
        |}""".stripMargin
    )
  }

  test("the report names the Java method and the replacement") {
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    assertEquals(
      found(source),
      List("java.lang.Double.isFinite is all that isFinite of the standard library calls; write value.isFinite")
    )
  }

  test("a call under a placeholder is rewritten on the placeholder") {
    assertRewritten(
      """object Lints {
        |  def check(values: List[Double]): Boolean = values.exists(java.lang.Double.isFinite(_))
        |}""".stripMargin,
      """object Lints {
        |  def check(values: List[Double]): Boolean = values.exists(_.isFinite)
        |}""".stripMargin
    )
  }

  test("a StringOps extension is rewritten") {
    assertRewritten(
      """object Lints {
        |  def check(text: String): Int = Integer.parseInt(text)
        |}""".stripMargin,
      """object Lints {
        |  def check(text: String): Int = text.toInt
        |}""".stripMargin
    )
  }

  test("a call on a bracketed receiver stays bare") {
    assertRewritten(
      """object Lints {
        |  def check(text: String): Boolean = Character.isDigit(text.charAt(0))
        |}""".stripMargin,
      """object Lints {
        |  def check(text: String): Boolean = text.charAt(0).isDigit
        |}""".stripMargin
    )
  }

  test("a compound first argument is parenthesised") {
    assertRewritten(
      """object Lints {
        |  def check(a: Double, b: Double): Boolean = java.lang.Double.isFinite(a + b)
        |}""".stripMargin,
      """object Lints {
        |  def check(a: Double, b: Double): Boolean = (a + b).isFinite
        |}""".stripMargin
    )
  }

  test("isNaN of a compound argument is not reported") {
    // (a + b).isNaN types as java.lang.Double.isNaN(), the instance method of the boxed class, on every library
    // version, so it resolves to no forwarder of the static java.lang.Double.isNaN(double).
    val source = """object Lints {
                   |  def check(a: Double, b: Double): Boolean = java.lang.Double.isNaN(a + b)
                   |}""".stripMargin
    assertEquals(found(source), Nil, s"in $libraryVersion")
  }

  test("Math.max of two Ints becomes the RichInt method") {
    assertRewritten(
      """object Lints {
        |  def check(a: Int, b: Int): Int = Math.max(a, b)
        |}""".stripMargin,
      """object Lints {
        |  def check(a: Int, b: Int): Int = a.max(b)
        |}""".stripMargin
    )
  }

  test("Math.max of a Long and an Int becomes the RichLong method") {
    assertRewritten(
      """object Lints {
        |  def check(a: Long, b: Int): Long = Math.max(a, b)
        |}""".stripMargin,
      """object Lints {
        |  def check(a: Long, b: Int): Long = a.max(b)
        |}""".stripMargin
    )
  }

  test("Math.sqrt becomes the package function") {
    assertRewritten(
      """object Lints {
        |  def check(x: Double): Double = Math.sqrt(x)
        |}""".stripMargin,
      """object Lints {
        |  def check(x: Double): Double = math.sqrt(x)
        |}""".stripMargin
    )
  }

  test("Math.sqrt of an Int argument becomes the package function") {
    assertRewritten(
      """object Lints {
        |  def check(count: Int): Double = Math.sqrt(count)
        |}""".stripMargin,
      """object Lints {
        |  def check(count: Int): Double = math.sqrt(count)
        |}""".stripMargin
    )
  }

  test("a RichLong extension is rewritten") {
    assertRewritten(
      """object Lints {
        |  def check(value: Long): String = java.lang.Long.toHexString(value)
        |}""".stripMargin,
      """object Lints {
        |  def check(value: Long): String = value.toHexString
        |}""".stripMargin
    )
  }

  test("overloads of a Java static are different targets") {
    val source = """object Lints {
                   |  def ints(a: Int): Int = Math.abs(a)
                   |  def doubles(x: Double): Double = Math.abs(x)
                   |}""".stripMargin
    assertEquals(found(source).size, 2)
    assertEquals(
      rewritten(source),
      """object Lints {
        |  def ints(a: Int): Int = a.abs
        |  def doubles(x: Double): Double = x.abs
        |}""".stripMargin
    )
  }

  test("calls without an accepted form are not reported") {
    val source = """object Lints {
                   |  def calls(text: String, x: Double, value: Object): Any = List(
                   |    Integer.parseInt(text, 16),
                   |    java.lang.Boolean.parseBoolean(text),
                   |    java.lang.Double.valueOf(x),
                   |    java.util.Objects.requireNonNull(value),
                   |    String.valueOf(x)
                   |  )
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a numeric conversion around the first argument stops the receiver form") {
    val source = """object Lints {
                   |  def check(count: Int): Boolean = java.lang.Double.isFinite(count)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a literal first argument stops the receiver form") {
    val source = """object Lints {
                   |  def check(): Boolean = java.lang.Double.isNaN(1.5)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a suppressed call is not reported") {
    val source = """object Lints {
                   |  @SuppressWarnings(Array("bonsai:forwarded-static"))
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    assertEquals(found(source), Nil)
  }

  test("a classpath entry that no file backs is passed over") {
    val directory = java.nio.file.Files.createTempDirectory("forwarders")
    val entries   = Forwarders.entries(Seq(java.net.URI("jar:file:/nowhere/absent.jar!/").toURL, directory.toUri.toURL))
    assertEquals(entries, Seq(directory))
  }

  test("a disabled check reports nothing and reads no class file") {
    Forwarders.Cache.set(None)
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    assertEquals(found(source, "disable=forwarded-static"), Nil)
    assertEquals(Forwarders.Cache.get(), None)
  }

  test("the cache reads once for the same identity") {
    val identity                = Forwarders.Identity("test", 0L, 0L)
    val reads                   = AtomicInteger()
    def build: Forwarders.Index = {
      reads.incrementAndGet()
      Forwarders.Index(Map.empty)
    }
    val first  = Forwarders.cached(identity)(build)
    val second = Forwarders.cached(identity)(build)
    assert(first eq second)
    assertEquals(reads.get(), 1)
  }

  test("a second compilation reuses the index") {
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    Forwarders.Cache.set(None)
    assertEquals(found(source).size, 1)
    val first = Forwarders.Cache.get().map { case (_, index) => index }.getOrElse(fail("nothing cached"))
    assertEquals(found(source).size, 1)
    val second = Forwarders.Cache.get().map { case (_, index) => index }.getOrElse(fail("nothing cached"))
    assert(first eq second)
  }

  test("an index another compilation cached while this one read the library is the one both use") {
    val identity = Forwarders.Identity("library.jar", 1, 1)
    val theirs   = Forwarders.Index(Map.empty)
    Forwarders.Cache.set(None)
    val used = Forwarders.cached(identity) {
      Forwarders.Cache.set(Some((identity, theirs)))
      Forwarders.Index(Map.empty)
    }
    assert(used eq theirs)
    assert(Forwarders.Cache.get().exists { case (_, index) => index eq theirs })
    Forwarders.Cache.set(None)
  }

  test("the cache holds the index and its identity, nothing of the compiler") {
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    Forwarders.Cache.set(None)
    assertEquals(found(source).size, 1)
    val (identity, index) = Forwarders.Cache.get().getOrElse(fail("nothing cached"))
    val classes           = identity.getClass :: index.getClass ::
      index.targets.toList.flatMap { case (target, methods) => target.getClass :: methods.toList.map(_.getClass) }
    val fields = classes.flatMap(cls => cls.getDeclaredFields.map(_.getType.getName))
    assert(fields.forall(name => !name.startsWith("dotty.") && !name.startsWith("scala.tools.")), fields)
  }

  test("the index is read from the entry holding scala.Predef") {
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    val location = Paths.get(scala.Predef.getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
    Forwarders.Cache.set(None)
    assertEquals(found(source).size, 1)
    val (identity, index) = Forwarders.Cache.get().getOrElse(fail("nothing cached"))
    assertEquals(Paths.get(identity.path).toRealPath(), location.toRealPath())
    val finite = index(target("java/lang/Double", "isFinite", "(D)Z"))
    assert(finite.nonEmpty, s"in $libraryVersion: $finite")
  }

  test("the read the first call adds and the time of a second compilation") {
    val source = """object Lints {
                   |  def check(value: Double): Boolean = java.lang.Double.isFinite(value)
                   |}""".stripMargin
    Forwarders.Cache.set(None)
    val cold = timed(found(source).size)
    val warm = timed(found(source).size)
    println(s"first compilation with the library read: $cold ms, second compilation: $warm ms")
    assert(cold >= 0 && warm >= 0)
  }

  private def timed(action: => Any): Long = {
    val started = Instant.now()
    action
    Duration.between(started, Instant.now()).toMillis
  }
}
