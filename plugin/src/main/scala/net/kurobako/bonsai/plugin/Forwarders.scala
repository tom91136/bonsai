package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Contexts.ctx
import dotty.tools.dotc.core.Decorators.toTermName
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.TypeErasure
import dotty.tools.dotc.core.Types.MethodType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.rewrites.Rewrites.ActionPatch
import java.io.ByteArrayInputStream
import java.io.DataInputStream
import java.net.URL
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import java.util.concurrent.atomic.AtomicReference
import java.util.zip.ZipFile
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.StreamConverters.*
import scala.reflect.Selectable.reflectiveSelectable
import scala.util.Using

// The standard library methods that only forward to a static method elsewhere, and the target at the end of each chain.
private object Forwarders {

  /** A method by its owner's internal name, its name, and its descriptor. */
  case class Target(owner: String, name: String, descriptor: String)

  /** A method that only forwards, with the flags a caller has to respect to call it. */
  case class Method(owner: String, name: String, descriptor: String, isStatic: Boolean, isPublic: Boolean)

  class Index(val targets: Map[Target, Set[Method]]) {

    def apply(target: Target): Set[Method] = targets.getOrElse(target, Set.empty)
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

  def read(classes: Iterable[Array[Byte]]): Index = {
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

  val Checks: Set[Check] = Set(Check.ForwardedStatic)

  // The index of the library of the compilation, and the identity of what it was read from, kept for the next
  // compilation in this JVM. A different library replaces it, and of compilations running in parallel the first to
  // cache an index for a library gives it to all.
  val Cache: AtomicReference[Option[(Identity, Index)]] = AtomicReference[Option[(Identity, Index)]](None)

  case class Identity(path: String, size: Long, lastModified: Long)

  def cached(identity: Identity)(build: => Index): Index =
    Cache.get() match {
      case Some((known, index)) if known == identity => index
      case _                                         =>
        val index = build
        Cache.updateAndGet {
          case kept @ Some((known, _)) if known == identity => kept
          case _                                            => Some((identity, index))
        }.fold(index)((_, kept) => kept)
    }

  // The index of the library the compilation uses, read from the classpath entry that holds scala.Predef on first use.
  private def index(using Context): Index =
    library match {
      case Some(entry) =>
        cached(Identity(entry.toString, Files.size(entry), Files.getLastModifiedTime(entry).toMillis)) {
          read(classFiles(entry))
        }
      case None => Index(Map.empty)
    }

  // The classpath entry, a jar or a directory, that holds the standard library: the first entry of the compiler's
  // classpath that contains the class file of scala.Predef.
  private def library(using Context): Option[Path] = {
    val urls = classPathURLs
    val key  = urls.map(_.toString)
    Located.get() match {
      case Some((known, entry)) if known == key => entry
      case _                                    =>
        val file  = defn.ScalaPredefModuleClass.fullName.toString.replace('.', '/') + ".class"
        val entry = entries(urls).find(holds(_, file))
        Located.set(Some((key, entry)))
        entry
    }
  }

  // a patch release may change the declared result type of asURLs (Seq in 3.10.0, Iterable in 3.10.1), so it is called
  // by name, which links on every patch release of the line the plugin was built for
  private def classPathURLs(using Context): Seq[URL] = {
    val classPath: { def asURLs: Iterable[URL] } = ctx.platform.classPath
    classPath.asURLs.toSeq
  }

  private val Located = AtomicReference[Option[(Seq[String], Option[Path])]](None)

  def entries(urls: Seq[URL]): Seq[Path] =
    urls.collect { case url if url.getProtocol == "file" => Paths.get(url.toURI) }

  private def holds(entry: Path, file: String): Boolean =
    if (Files.isDirectory(entry)) Files.exists(entry.resolve(file))
    else if (Files.isRegularFile(entry))
      Using.resource(ZipFile(entry.toFile))(jar => Option(jar.getEntry(file)).isDefined)
    else false

  private def classFiles(entry: Path): List[Array[Byte]] =
    if (Files.isDirectory(entry))
      Using.resource(Files.walk(entry)) { files =>
        files
          .toScala(List)
          .filter(file => Files.isRegularFile(file) && file.getFileName.toString.endsWith(".class"))
          .map(file => Files.readAllBytes(file))
      }
    else
      Using.resource(ZipFile(entry.toFile)) { jar =>
        jar.entries.asScala
          .filter(entry => !entry.isDirectory && entry.getName.endsWith(".class"))
          .map(entry => Using.resource(jar.getInputStream(entry))(_.readAllBytes()))
          .toList
      }
}

// Reports a call written in the source of a static method defined in Java where the standard library has a method that
// only forwards to it, with the Scala spelling as the fix. The forwarders come from the library the compilation uses,
// read once per JVM.
private class Forwarders(checks: Checks)(using Context) extends tpd.TreeTraverser {

  import Forwarders.*

  private case class Form(name: String, text: String, arguments: Int, owner: String)

  private lazy val forwarders = Forwarders.index

  private var enclosing = List.empty[Symbol] // scalafix:ok DisableSyntax.var

  override def traverse(tree: tpd.Tree)(using Context): Unit =
    tree match {
      case definition: tpd.DefDef if !definition.symbol.isAnonymousFunction =>
        enclosing = definition.symbol :: enclosing
        try traverseChildren(tree)
        finally enclosing = enclosing.tail
      case _ =>
        tree match {
          case application: tpd.Apply => check(application)
          case _                      => ()
        }
        traverseChildren(tree)
    }

  private def check(application: tpd.Apply)(using Context): Unit = {
    val callee = application.fun.symbol
    if (
      callee.exists && callee.is(Flags.JavaDefined) && callee.is(Flags.JavaStatic) && !callee.isConstructor &&
      !callee.is(Flags.JavaVarargs) && Calls.termClauses(callee).size == 1 && application.args.nonEmpty &&
      Trees.real(application)
    )
      descriptor(callee).foreach { full =>
        val target = Target(staticOwner(callee), callee.name.toString, full)
        val found  = forwarders(target)
        if (found.nonEmpty) {
          val form = chosen(receiverForms(application, target, found))
            .orElse(chosen(functionForms(application, target, found)))
          form.foreach { accepted =>
            val message = s"${Calls.qualified(callee)} is all that ${accepted.name} of the standard library calls; " +
              s"write ${accepted.text}"
            checks(
              Check.ForwardedStatic,
              message,
              application.srcPos,
              List(ActionPatch(application.sourcePos, accepted.text))
            )
          }
        }
      }
  }

  // The class file name of the class a Java static belongs to, which the compiler spells as its module class.
  private def staticOwner(symbol: Symbol)(using Context): String = {
    val owner = symbol.owner
    val named = if (owner.is(Flags.ModuleClass)) owner.companionClass else owner
    (if (named.exists) named else owner).binaryClassName.replace('.', '/').stripSuffix("$")
  }

  private def ownerName(symbol: Symbol)(using Context): String = symbol.binaryClassName.replace('.', '/')

  private def descriptor(symbol: Symbol)(using Context): Option[String] =
    TypeErasure.erasure(symbol.info) match {
      case method: MethodType =>
        for {
          arguments <- Trees.sequence(method.paramInfos.map(render))
          result    <- render(method.resType)
        } yield arguments.mkString("(", "", ")") + result
      case _ => None
    }

  private def render(tpe: Type)(using Context): Option[String] = {
    val widened = tpe.widen.dealias
    val symbol  = widened.typeSymbol
    if (symbol == defn.UnitClass) Some("V")
    else if (symbol == defn.BooleanClass) Some("Z")
    else if (symbol == defn.ByteClass) Some("B")
    else if (symbol == defn.ShortClass) Some("S")
    else if (symbol == defn.CharClass) Some("C")
    else if (symbol == defn.IntClass) Some("I")
    else if (symbol == defn.LongClass) Some("J")
    else if (symbol == defn.FloatClass) Some("F")
    else if (symbol == defn.DoubleClass) Some("D")
    else
      widened match {
        case defn.ArrayOf(element) => render(element).map("[" + _)
        case _                     =>
          val symbol = widened.classSymbol
          if (symbol.exists) Some("L" + ownerName(symbol) + ";") else None
      }
  }

  private def firstParameter(descriptor: String): Option[String] = {
    @tailrec
    def end(at: Int): Int = descriptor.charAt(at) match {
      case '[' => end(at + 1)
      case 'L' => descriptor.indexOf(';', at) + 1
      case _   => at + 1
    }
    if (descriptor.startsWith("(") && descriptor.length > 1 && descriptor.charAt(1) != ')')
      Some(descriptor.substring(1, end(1)))
    else None
  }

  private def parameterTypes(descriptor: String): String = descriptor.take(descriptor.indexOf(')') + 1)

  private def packagePath(owner: String): Option[List[String]] = owner.split('/').toList match {
    case parts :+ "package$" => Some(parts)
    case _                   => None
  }

  private val Extension = """^(.*?)\$extension\d*$""".r

  private def baseName(name: String): String = name match {
    case Extension(base) => base
    case other           => other
  }

  private def receiverForms(application: tpd.Apply, target: Target, found: Set[Method])(using Context): List[Form] = {
    val arguments = application.args
    val first     = Calls.unconverted(arguments.head)
    val expected  = firstParameter(target.descriptor)
    val spliced   = arguments.tail.map(untpd.TypedSplice(_))
    val count     = spliced.size
    val texts     = arguments.tail.map(Trees.text(_))
    val suffix    = if (texts.isEmpty) "" else texts.mkString("(", ", ", ")")
    if (Trees.constant(first) || render(first.tpe) != expected) Nil
    else {
      val written = Trees.text(first)
      val bare    = if (simple(written)) written else s"($written)"
      found.toList.filter(method => firstParameter(method.descriptor) == expected).flatMap { method =>
        val name = baseName(method.name)
        typed(selection(first, name, spliced)).flatMap(result =>
          Option.when(belongsToCompanion(result, method))(
            Form(name, s"$bare.$name$suffix", count, method.owner)
          )
        )
      }
    }
  }

  private def functionForms(application: tpd.Apply, target: Target, found: Set[Method])(using Context): List[Form] = {
    val spliced = application.args.map(untpd.TypedSplice(_))
    val count   = spliced.size
    val suffix  = application.args.map(Trees.text(_)).mkString("(", ", ", ")")
    found.toList
      .filter(method =>
        method.isPublic && packagePath(method.owner).nonEmpty &&
          parameterTypes(method.descriptor) == parameterTypes(target.descriptor)
      )
      .flatMap { method =>
        val path = packagePath(method.owner).getOrElse(Nil)
        val name = baseName(method.name)
        typed(function(path, name, spliced)).flatMap(result =>
          Option.when(resolvesTo(result, method))(
            Form(name, path.mkString(".").stripPrefix("scala.") + "." + name + suffix, count, method.owner)
          )
        )
      }
  }

  private def belongsToCompanion(result: tpd.Tree, method: Method)(using Context): Boolean =
    Calls.selected(result).map(_.symbol).exists { resolved =>
      resolved.exists && ownerName(resolved.owner) == companion(method.owner)
    }

  private def companion(owner: String): String = if (owner.endsWith("$")) owner.dropRight(1) else owner + "$"

  private def chosen(forms: List[Form])(using Context): Option[Form] =
    forms.filterNot(standsIn(_)).minByOption(form => (form.name, form.text))

  // A class that stands in for the library's, which keeps the methods of Int in Int or in RichInt depending on its
  // version: the form would call the method around it.
  private def standsIn(form: Form)(using Context): Boolean = {
    val library = form.owner.split('/').last.stripSuffix("$").stripPrefix("Rich")
    enclosing.headOption.exists(method =>
      method.name.toString == form.name && Calls.termClauses(method).map(_.size).sum == form.arguments &&
        method.owner.name.toString.stripSuffix("$").stripPrefix("Rich") == library
    )
  }

  private def resolvesTo(result: tpd.Tree, method: Method)(using Context): Boolean =
    Calls.selected(result).map(_.symbol).exists { resolved =>
      resolved.exists && ownerName(resolved.owner) == method.owner && resolved.name.toString == method.name &&
      descriptor(resolved).contains(method.descriptor)
    }

  private def selection(receiver: tpd.Tree, name: String, arguments: List[untpd.Tree]): untpd.Tree = {
    val selected = untpd.Select(untpd.TypedSplice(receiver), name.toTermName)
    if (arguments.isEmpty) selected else untpd.Apply(selected, arguments)
  }

  private def function(path: List[String], name: String, arguments: List[untpd.Tree]): untpd.Tree =
    untpd.Apply(untpd.Select(reference(path), name.toTermName), arguments)

  private def reference(path: List[String]): untpd.Tree =
    path.tail.foldLeft[untpd.Tree](untpd.Ident(path.head.toTermName))((tree, name) =>
      untpd.Select(tree, name.toTermName)
    )

  // Types the form in a typer state that is thrown away, so nothing it reports or constrains reaches the compilation.
  // It types as the typer phase does, which is the only phase besides inlining that allows the implicit searches a
  // selection needs.
  private def typed(untyped: untpd.Tree)(using Context): Option[tpd.Tree] = {
    val nested = ctx.fresh.setPhase(ctx.base.typerPhase).setExploreTyperState()
    val result = ctx.typer.typed(untyped)(using nested)
    Option.when(!nested.reporter.hasErrors)(result)
  }

  // Whether the text is one expression a selection can follow without parentheses: outside brackets only letters,
  // digits, `_`, `$`, and `.`, with bracketed groups counted in, and no quote.
  @tailrec
  private def simple(text: String, at: Int = 0, round: Int = 0, square: Int = 0, curly: Int = 0): Boolean =
    if (at >= text.length) round == 0 && square == 0 && curly == 0
    else
      text.charAt(at) match {
        case '('        => simple(text, at + 1, round + 1, square, curly)
        case ')'        => round > 0 && simple(text, at + 1, round - 1, square, curly)
        case '['        => simple(text, at + 1, round, square + 1, curly)
        case ']'        => square > 0 && simple(text, at + 1, round, square - 1, curly)
        case '{'        => simple(text, at + 1, round, square, curly + 1)
        case '}'        => curly > 0 && simple(text, at + 1, round, square, curly - 1)
        case '"' | '\'' => false
        case char       =>
          (round > 0 || square > 0 || curly > 0 ||
            char.isLetterOrDigit || char == '_' || char == '$' || char == '.') &&
          simple(text, at + 1, round, square, curly)
      }
}
