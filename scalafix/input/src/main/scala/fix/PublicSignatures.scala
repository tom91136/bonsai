/*
rule = PublicSignatures
 */
package fix

import cats.effect.IO

object PublicSignatures {
  def store(key: String, value: Any): Unit                 = ()     // assert: PublicSignatures.any-type
  def bounds: (Int, Int)                                   = (0, 1) // assert: PublicSignatures.tuple-type
  def resize(width: Int, height: Int, depth: Int): Unit    = ()     // assert: PublicSignatures.primitive-run
  def label(text: String, width: Int, height: Int): String = text
  def matrix(rows: Int, columns: Int, scale: Double): Unit = ()
  def assemble(source: String, tools: (assembler: String, disassembler: Option[String])): Unit = ()
  def multiplyAdd(left: Long, right: Long, addend: Long): Long = left // assert: PublicSignatures.primitive-run
  def encode(value: Long, signed: Boolean = false, octal: Boolean = false, padded: Boolean = false): String = ""
  def storeRef(value: AnyRef): Unit                                                         = ()     // assert: PublicSignatures.any-type
  def storeObject(value: java.lang.Object): Unit                                            = ()     // assert: PublicSignatures.any-type
  def indent(first: String, second: String, third: String): String                          = first  // assert: PublicSignatures.primitive-run
  private def internal(value: Any): (Int, Int)                                              = (0, 0)
  override def toString: String = "PublicSignatures"

  def plane(x: Int, y: Int, z: Int): Unit = ()

  def area(x: Int, y: Int, z: Int, w: Int): Int = x

  private object Internal {
    def resize(width: Int, height: Int, depth: Int): Unit = ()
  }

  def local(): Unit = {
    def resize(width: Int, height: Int, depth: Int): Unit = ()
    resize(width = 1, height = 2, depth = 3)
  }

  extension (value: Int) {
    def clamp(low: Int, high: Int, step: Int): Int = value // assert: PublicSignatures.primitive-run
  }
}

def topLevelPublic(value: Any): Unit = () // assert: PublicSignatures.any-type

trait PublicSource {
  def fetch(key: String): (String, Int) // assert: PublicSignatures.tuple-type
  def store(key: String, value: Any): Unit // assert: PublicSignatures.any-type
  def resize(width: Int, height: Int, depth: Int): Unit // assert: PublicSignatures.primitive-run
  def named(key: String): (name: String, size: Int)
  protected def hidden(key: String): (String, Int)
}

object PublicWrapped {
  def latest: Option[(String, Int)] = None // assert: PublicSignatures.tuple-type
  def all(pairs: Vector[(Long, Long)]): Int = pairs.size // assert: PublicSignatures.tuple-type
  def page(items: Seq[(String, Int)]): Int = items.size // assert: PublicSignatures.tuple-type
  def sorted(items: IndexedSeq[(Int, Int)]): Int = items.size // assert: PublicSignatures.tuple-type
  def batches(source: Iterator[(Int, Int)]): Int = 0 // assert: PublicSignatures.tuple-type
  def lazily(source: LazyList[(Int, Int)]): Int = 0 // assert: PublicSignatures.tuple-type
  def slots(source: Array[(Int, Int)]): Int = source.length // assert: PublicSignatures.tuple-type
  def unique(source: Set[(Int, Int)]): Int = source.size // assert: PublicSignatures.tuple-type
  def grid(source: List[(Int, Int)]): Int = source.size // assert: PublicSignatures.tuple-type
  def nested(key: String): IO[Option[(String, Int)]] = ??? // assert: PublicSignatures.tuple-type
  def load[F[_]](key: String): F[(String, Int)] = ??? // assert: PublicSignatures.tuple-type
  def stream[C[_] <: IterableOnce[?]](key: String): C[(String, Int)] = ???
  def table(key: String): Map[String, Option[(String, Int)]] = ???
  def callback: Option[Int => (String, Int)] = None
  def order: Ordering[(String, Int)] = ???
  def fields: Option[(name: String, size: Int)] = None
  opaque type Batch[A] = List[A]
  def batch(key: String): Batch[(Int, Int)] = ???
}

object PublicConstructors {
  case class Store(key: String, value: Any)              // assert: PublicSignatures.any-type
  case class Span(bounds: (Int, Int))                    // assert: PublicSignatures.tuple-type
  case class Lenient(key: String, value: Any = null)     // assert: PublicSignatures.any-type
  case class Feed(pairs: List[(String, Int)])            // assert: PublicSignatures.tuple-type
  case class Sealed private (key: String, value: Any)
  case class Options(width: Int, height: Int, depth: Int = 0)
  case class Point(x: Int, y: Int, z: Int)
  case class Cuboid(width: Int, height: Int, depth: Int)
  case class Scoped(name: String)(using scope: Any)
  case class Named(source: (name: String, size: Int))
  case class Index(rows: Map[String, (String, Int)])
  class Shape(width: Int, height: Int, depth: Int)
  class Holder(value: Any)
  private case class Hidden(value: Any)
  private object Vault {
    case class Slot(width: Int, height: Int, depth: Int)
  }
}

private case class Ticket(value: Any)
