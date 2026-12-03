package net.kurobako.bonsai.java

object Descriptors {

  enum Primitive(val descriptor: String) {
    case Boolean extends Primitive("Z")
    case Byte    extends Primitive("B")
    case Short   extends Primitive("S")
    case Int     extends Primitive("I")
    case Long    extends Primitive("J")
    case Char    extends Primitive("C")
    case Float   extends Primitive("F")
    case Double  extends Primitive("D")
    case Void    extends Primitive("V")
  }

  val Object: String = "Ljava/lang/Object;"

  def array(element: String): String = s"[$element"

  def clazz(binary: String): String = s"L${binary.replace('.', '/')};"

  def key(owner: String, name: String, parameters: Seq[String], result: String): String =
    s"$owner.$name(${parameters.mkString})$result"
}
