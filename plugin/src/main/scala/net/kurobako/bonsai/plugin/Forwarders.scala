package net.kurobako.bonsai.plugin

import java.io.ByteArrayInputStream
import java.io.DataInputStream
import scala.annotation.tailrec
import scala.collection.mutable

// The standard library methods that only forward to a static method elsewhere, and the target at the end of each chain.
private object Forwarders {

  /** A method by its owner's internal name, its name, and its descriptor. */
  case class Target(owner: String, name: String, descriptor: String)

  /** A method that only forwards, with the flags a caller has to respect to call it. */
  case class Method(owner: String, name: String, descriptor: String, isStatic: Boolean, isPublic: Boolean)

  class Index(private val byTarget: Map[Target, Set[Method]]) {

    def apply(target: Target): Set[Method] = byTarget.getOrElse(target, Set.empty)

    def targets: Set[Target] = byTarget.keySet
  }

  private case class Call(opcode: Int, owner: String, name: String, descriptor: String)

  private case class Candidate(method: Method, call: Call)

  private enum Stage {
    case Start, Module, Popped, Loaded, Invoke, Done
  }

  private val Code        = "Code"
  private val ModuleField = "MODULE$"

  private val AccPublic = 0x0001
  private val AccStatic = 0x0008

  private val Pop = 0x57

  private val ILoad  = 0x15
  private val LLoad  = 0x16
  private val FLoad  = 0x17
  private val DLoad  = 0x18
  private val ALoad  = 0x19
  private val ILoad0 = 0x1a
  private val ALoad3 = 0x2d

  private val IReturn         = 0xac
  private val LReturn         = 0xad
  private val FReturn         = 0xae
  private val DReturn         = 0xaf
  private val AReturn         = 0xb0
  private val Return          = 0xb1
  private val GetStatic       = 0xb2
  private val InvokeVirtual   = 0xb6
  private val InvokeStatic    = 0xb8
  private val InvokeInterface = 0xb9

  def read(classes: IterableOnce[Array[Byte]]): Index = {
    val owners     = mutable.Set.empty[String]
    val candidates = mutable.Map.empty[Target, Candidate]
    classes.foreach(bytes => readClass(bytes, owners, candidates))
    val byTarget = resolve(candidates, owners, Map.empty).toList
      .groupMap { case (_, target) => target } { case (key, _) => candidates(key).method }
      .view
      .mapValues(_.toSet)
      .toMap
    Index(byTarget)
  }

  @tailrec
  private def resolve(
      candidates: mutable.Map[Target, Candidate],
      owners: mutable.Set[String],
      found: Map[Target, Target]
  ): Map[Target, Target] = {
    val grown = candidates.foldLeft(found) { case (current, (key, candidate)) =>
      if (current.contains(key)) current
      else
        reached(candidate, owners, current) match {
          case Some(target) => current.updated(key, target)
          case None         => current
        }
    }
    if (grown.size == found.size) grown else resolve(candidates, owners, grown)
  }

  private def reached(candidate: Candidate, owners: mutable.Set[String], found: Map[Target, Target]): Option[Target] = {
    val call = candidate.call
    if (call.opcode == InvokeStatic && !owners(call.owner)) Some(Target(call.owner, call.name, call.descriptor))
    else found.get(Target(call.owner, call.name, call.descriptor))
  }

  private def readClass(
      bytes: Array[Byte],
      owners: mutable.Set[String],
      candidates: mutable.Map[Target, Candidate]
  ): Unit = {
    val input = DataInputStream(ByteArrayInputStream(bytes))
    input.readInt()
    input.readUnsignedShort()
    input.readUnsignedShort()
    val pool = Pool.read(input)
    input.readUnsignedShort()
    val owner = pool.className(input.readUnsignedShort())
    owners += owner
    input.readUnsignedShort()
    input.skipNBytes(input.readUnsignedShort() * 2)
    skipMembers(input)
    readMethods(input, pool, owner, candidates)
  }

  private def skipMembers(input: DataInputStream): Unit = {
    @tailrec
    def member(at: Int): Unit =
      if (at > 0) {
        input.skipNBytes(6)
        skipAttributes(input)
        member(at - 1)
      }
    member(input.readUnsignedShort())
  }

  private def skipAttributes(input: DataInputStream): Unit = {
    @tailrec
    def attribute(at: Int): Unit =
      if (at > 0) {
        input.skipNBytes(2)
        input.skipNBytes(input.readInt())
        attribute(at - 1)
      }
    attribute(input.readUnsignedShort())
  }

  private def readMethods(
      input: DataInputStream,
      pool: Pool,
      owner: String,
      candidates: mutable.Map[Target, Candidate]
  ): Unit = {
    @tailrec
    def method(at: Int): Unit =
      if (at > 0) {
        readMethod(input, pool, owner, candidates)
        method(at - 1)
      }
    method(input.readUnsignedShort())
  }

  private def readMethod(
      input: DataInputStream,
      pool: Pool,
      owner: String,
      candidates: mutable.Map[Target, Candidate]
  ): Unit = {
    val access     = input.readUnsignedShort()
    val name       = pool.utf8(input.readUnsignedShort())
    val descriptor = pool.utf8(input.readUnsignedShort())
    val target     = Target(owner, name, descriptor)
    @tailrec
    def attribute(at: Int): Unit =
      if (at > 0) {
        val kind   = pool.utf8(input.readUnsignedShort())
        val length = input.readInt()
        if (kind == Code) readCode(input.readNBytes(length), pool, target, access, candidates)
        else input.skipNBytes(length)
        attribute(at - 1)
      }
    attribute(input.readUnsignedShort())
  }

  private def readCode(
      bytes: Array[Byte],
      pool: Pool,
      target: Target,
      access: Int,
      candidates: mutable.Map[Target, Candidate]
  ): Unit = {
    val input = DataInputStream(ByteArrayInputStream(bytes))
    input.readUnsignedShort()
    input.readUnsignedShort()
    val code     = input.readNBytes(input.readInt())
    val handlers = input.readUnsignedShort()
    if (handlers == 0)
      shape(code, pool, access, target.descriptor).foreach { call =>
        candidates(target) = Candidate(
          Method(target.owner, target.name, target.descriptor, (access & AccStatic) != 0, (access & AccPublic) != 0),
          call
        )
      }
  }

  private def shape(code: Array[Byte], pool: Pool, access: Int, descriptor: String): Option[Call] = {
    val arguments = parameters(access, descriptor)
    val returns   = returnOpcode(descriptor)

    @tailrec
    def walk(at: Int, count: Int, stage: Stage, loaded: Int, call: Option[Call]): Option[Call] =
      if (at >= code.length) call.filter(_ => stage == Stage.Done && arguments.nonEmpty)
      else if (count > arguments.length + 4) None
      else {
        val opcode = code(at) & 0xff
        opcode match {
          case load if load >= ILoad && load <= ALoad3 =>
            val (family, slot, width) =
              if (load >= ILoad0) (ILoad + (load - ILoad0) / 4, (load - ILoad0) % 4, 1)
              else (load, code(at + 1) & 0xff, 2)
            if (loaded < arguments.length && arguments(loaded)._1 == slot && arguments(loaded)._2 == family)
              walk(at + width, count + 1, Stage.Loaded, loaded + 1, call)
            else None
          case GetStatic =>
            val field = unsigned(code, at + 1)
            if (stage == Stage.Start && pool.memberName(field) == ModuleField)
              walk(at + 3, count + 1, Stage.Module, loaded, call)
            else None
          case InvokeStatic | InvokeVirtual | InvokeInterface =>
            val callee = unsigned(code, at + 1)
            if (stage != Stage.Invoke && stage != Stage.Done && loaded == arguments.length)
              walk(
                at + 3,
                count + 1,
                Stage.Invoke,
                loaded,
                Some(Call(opcode, pool.memberOwner(callee), pool.memberName(callee), pool.memberDescriptor(callee)))
              )
            else None
          case Pop =>
            if (stage == Stage.Module) walk(at + 1, count + 1, Stage.Popped, loaded, call) else None
          case returned if returned == returns =>
            if (stage == Stage.Invoke) walk(at + 1, count + 1, Stage.Done, loaded, call) else None
          case _ => None
        }
      }
    walk(0, 0, Stage.Start, 0, None)
  }

  private def parameters(access: Int, descriptor: String): Array[(Int, Int)] = {
    @tailrec
    def walk(at: Int, slot: Int, found: List[(Int, Int)]): List[(Int, Int)] =
      descriptor.charAt(at) match {
        case ')'                         => found.reverse
        case 'J'                         => walk(at + 1, slot + 2, (slot, LLoad) :: found)
        case 'D'                         => walk(at + 1, slot + 2, (slot, DLoad) :: found)
        case 'F'                         => walk(at + 1, slot + 1, (slot, FLoad) :: found)
        case 'Z' | 'B' | 'C' | 'S' | 'I' => walk(at + 1, slot + 1, (slot, ILoad) :: found)
        case 'L'                         => walk(descriptor.indexOf(';', at) + 1, slot + 1, (slot, ALoad) :: found)
        case '['                         => walk(arrayEnd(descriptor, at), slot + 1, (slot, ALoad) :: found)
        case _                           => throw IllegalArgumentException(s"malformed descriptor $descriptor")
      }
    walk(1, if ((access & AccStatic) != 0) 0 else 1, Nil).toArray
  }

  @tailrec
  private def arrayEnd(descriptor: String, at: Int): Int = descriptor.charAt(at) match {
    case '[' => arrayEnd(descriptor, at + 1)
    case 'L' => descriptor.indexOf(';', at) + 1
    case _   => at + 1
  }

  private def returnOpcode(descriptor: String): Int =
    descriptor.charAt(descriptor.indexOf(')') + 1) match {
      case 'V'       => Return
      case 'J'       => LReturn
      case 'F'       => FReturn
      case 'D'       => DReturn
      case 'L' | '[' => AReturn
      case _         => IReturn
    }

  private def unsigned(code: Array[Byte], at: Int): Int = ((code(at) & 0xff) << 8) | (code(at + 1) & 0xff)

  private object Pool {
    def read(input: DataInputStream): Pool = {
      val count  = input.readUnsignedShort()
      val first  = Array.ofDim[Int](count)
      val second = Array.ofDim[Int](count)
      val text   = Array.ofDim[String](count)

      @tailrec
      def entries(at: Int): Unit =
        if (at < count) {
          val tag = input.readUnsignedByte()
          tag match {
            case 1                => text(at) = input.readUTF()
            case 3 | 4            => input.readInt()
            case 5 | 6            => input.readLong()
            case 7                => first(at) = input.readUnsignedShort()
            case 8                => input.readUnsignedShort()
            case 9 | 10 | 11 | 12 =>
              first(at) = input.readUnsignedShort()
              second(at) = input.readUnsignedShort()
            case 15 =>
              input.readUnsignedByte()
              input.readUnsignedShort()
            case 16      => input.readUnsignedShort()
            case 17 | 18 =>
              input.readUnsignedShort()
              input.readUnsignedShort()
            case 19 | 20 => input.readUnsignedShort()
            case _       => throw IllegalArgumentException(s"unknown constant pool tag $tag")
          }
          entries(if (tag == 5 || tag == 6) at + 2 else at + 1)
        }
      entries(1)
      Pool(first, second, text)
    }
  }

  private class Pool(
      private val first: Array[Int],
      private val second: Array[Int],
      private val text: Array[String]
  ) {

    def utf8(index: Int): String = text(index)

    def className(index: Int): String = text(first(index))

    def memberOwner(index: Int): String = className(first(index))

    def memberName(index: Int): String = text(first(second(index)))

    def memberDescriptor(index: Int): String = text(second(second(index)))
  }
}
