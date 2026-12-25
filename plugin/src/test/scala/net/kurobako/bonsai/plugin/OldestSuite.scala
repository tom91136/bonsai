package net.kurobako.bonsai.plugin

import java.util.jar.JarFile
import org.objectweb.asm.ClassReader
import org.objectweb.asm.ClassVisitor
import org.objectweb.asm.FieldVisitor
import org.objectweb.asm.Label
import org.objectweb.asm.MethodVisitor
import org.objectweb.asm.Opcodes
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.Using

object OldestSuite {
  private case class Member(owner: String, name: String, descriptor: String)

  private case class Declared(parents: Vector[String], members: Set[(String, String)])

  // The members the methods of a class name, but those of a method that handles their absence.
  private class Named extends ClassVisitor(Opcodes.ASM9) {
    val members: mutable.Set[Member] = mutable.Set.empty

    override def visitMethod(
        access: Int,
        name: String,
        descriptor: String,
        signature: String,
        exceptions: Array[String]
    ): MethodVisitor = new MethodVisitor(Opcodes.ASM9) {
      private val found   = mutable.Set.empty[Member]
      private val handled = mutable.Set.empty[String]

      override def visitTryCatchBlock(start: Label, end: Label, handler: Label, kind: String): Unit =
        handled ++= Option(kind): Unit

      override def visitFieldInsn(opcode: Int, owner: String, name: String, descriptor: String): Unit =
        found += Member(owner, name, descriptor): Unit

      override def visitMethodInsn(opcode: Int, owner: String, name: String, descriptor: String, interface: Boolean)
          : Unit = found += Member(owner, name, descriptor): Unit

      override def visitEnd(): Unit = if (!handled("java/lang/NoSuchMethodError")) members ++= found: Unit
    }
  }

  private def classes(jar: JarFile): Iterator[ClassReader] =
    jar.entries.asScala.filter(_.getName.endsWith(".class")).map(entry =>
      ClassReader(Using.resource(jar.getInputStream(entry))(_.readAllBytes()))
    )

  private class Members extends ClassVisitor(Opcodes.ASM9) {
    val members: mutable.Set[(String, String)] = mutable.Set.empty

    override def visitField(
        access: Int,
        name: String,
        descriptor: String,
        signature: String,
        value: Any
    ): FieldVisitor = {
      members += name -> descriptor
      super.visitField(access, name, descriptor, signature, value)
    }

    override def visitMethod(
        access: Int,
        name: String,
        descriptor: String,
        signature: String,
        exceptions: Array[String]
    ): MethodVisitor = {
      members += name -> descriptor
      super.visitMethod(access, name, descriptor, signature, exceptions)
    }
  }

  private def declared(reader: ClassReader): Declared = {
    val visitor = Members()
    reader.accept(visitor, ClassReader.SKIP_CODE)
    Declared(Option(reader.getSuperName).toVector ++ reader.getInterfaces, visitor.members.toSet)
  }

  private def platform(owner: String): Set[String] =
    Try(Class.forName(owner.replace('/', '.'), false, ClassLoader.getPlatformClassLoader)).toOption.toSet
      .flatMap(found => found.getMethods.map(_.getName))

  // The members the classes of `plugin` name in the compiler that the jars `compiler` hold, and that it lacks.
  private def missing(plugin: JarFile, compiler: Vector[JarFile]): Vector[Member] = {
    val known = (plugin +: compiler).flatMap(classes).map(reader => reader.getClassName -> declared(reader)).toMap
    def has(owner: String, member: (String, String)): Boolean = known.get(owner) match {
      case Some(found) => found.members(member) || found.parents.exists(has(_, member))
      case None        => platform(owner)(member._1)
    }
    classes(plugin).flatMap { reader =>
      val visitor = Named()
      reader.accept(visitor, ClassReader.SKIP_DEBUG | ClassReader.SKIP_FRAMES)
      visitor.members
    }.filter(_.owner.startsWith("dotty/tools/")).filterNot(member =>
      has(member.owner, member.name -> member.descriptor)
    )
      .toVector.distinct
  }
}

class OldestSuite extends munit.FunSuite {
  import OldestSuite.*

  test("the oldest patch of the line has every compiler member the plugin names") {
    Using.Manager { use =>
      val compiler = Isolated.oldest.map(path => use(JarFile(path.toFile)))
      assertEquals(missing(use(JarFile(Isolated.jar.toFile)), compiler), Vector.empty)
    }.get
  }

  test("casts are checked in the oldest patch of the line") {
    val source =
      """object Casts {
        |  def tested(value: Any): String = value.asInstanceOf[String]
        |  def untestable[A](values: List[Any]): List[A] = values.asInstanceOf[List[A]]
        |}
        |""".stripMargin
    val compiled = Isolated(Isolated.oldest).compile(Isolated.jar, Seq(Compilations.Source("Casts.scala", source)))
    assertEquals("""\[bonsai:as-instance-of\]""".r.findAllIn(compiled.diagnostics).size, 1, compiled.diagnostics)
  }
}
