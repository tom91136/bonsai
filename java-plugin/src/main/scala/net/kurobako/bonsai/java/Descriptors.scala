package net.kurobako.bonsai.java

import javax.lang.model.`type`.TypeKind

object Descriptors {

  enum Primitive(val descriptor: String, val kind: TypeKind) {
    case Boolean extends Primitive("Z", TypeKind.BOOLEAN)
    case Byte    extends Primitive("B", TypeKind.BYTE)
    case Short   extends Primitive("S", TypeKind.SHORT)
    case Int     extends Primitive("I", TypeKind.INT)
    case Long    extends Primitive("J", TypeKind.LONG)
    case Char    extends Primitive("C", TypeKind.CHAR)
    case Float   extends Primitive("F", TypeKind.FLOAT)
    case Double  extends Primitive("D", TypeKind.DOUBLE)
    case Void    extends Primitive("V", TypeKind.VOID)
  }

  val Object: String = "Ljava/lang/Object;"

  def array(element: String): String = s"[$element"

  def clazz(binary: String): String = s"L${binary.replace('.', '/')};"

  def key(owner: String, name: String, parameters: Seq[String], result: String): String =
    s"$owner.$name(${parameters.mkString})$result"
}
