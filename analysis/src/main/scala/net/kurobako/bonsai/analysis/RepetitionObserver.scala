package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Constants
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Types.MethodType
import dotty.tools.dotc.core.Types.PolyType
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.hashing.MurmurHash3

// Collects the constructions and closed expressions of each unit, one walk per unit.
private class RepetitionObserver(symbols: Symbols, callSites: CallSites, lines: Lines)(using Context) {
  import symbols.*

  private case class Owner(node: String, symbol: Symbol)

  private val constructions = mutable.ArrayBuffer.empty[Repetitions.Construction]
  private val occurrences   = mutable.ArrayBuffer.empty[Repetitions.Occurrence]
  private val children      = Children()
  // how much of an expression's source text a message shows
  private val ShownLength = 120

  def model: Repetitions.Model = Repetitions.Model(constructions.toVector, occurrences.toVector)

  def observe(tree: tpd.Tree)(using Context): Unit = {
    constructionsIn(tree, None)
    val (_, pending) = expressionsIn(tree, None, skip = false)
    pending.foreach(found => found.owner.flatMap(owner => occurrence(found.tree, owner)).foreach(occurrences += _))
  }

  private def constructionsIn(tree: tpd.Tree, owner: Option[Owner])(using Context): Unit = tree match {
    case definition: tpd.MemberDef =>
      val next = key(definition.symbol).fold(owner)(node => Some(Owner(node, definition.symbol)))
      children.of(definition).foreach(constructionsIn(_, next))
    case application: tpd.Apply =>
      construction(application, owner)
      children.of(application).foreach(constructionsIn(_, owner))
    case _ =>
      children.of(tree).foreach(constructionsIn(_, owner))
  }

  // A case class wide enough that a construction names each field, kept while the arguments are still trees.
  private def construction(application: tpd.Apply, owner: Option[Owner])(using Context): Unit = {
    val method = application.symbol
    val cls    = callSites.constructs(method)
    val first  = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (
      cls.exists && cls.is(Flags.CaseClass) && method.name.toString != "copy" && first.exists(_ eq application) &&
      !owner.exists(_.symbol.is(Flags.Synthetic))
    ) {
      val parameters = Calls.constructorParameters(cls)
      if (parameters.sizeIs >= Repetitions.WideFields && application.args.sizeIs == parameters.size) {
        if (application.args.forall(callSites.named(_))) {
          key(cls).foreach { node =>
            constructions += Repetitions.Construction(
              qualifiedName(cls),
              node,
              parameters.map(_.name.toString).toVector,
              application.args.map(argument => argumentKey(argument)).toVector,
              s"${lines.location(application.sourcePos)}:${application.span.point}",
              owner.flatMap(found => nodeOf(found.symbol)).exists(_.test),
              suppressions(cls)
            )
          }
        }
      }
    }
  }

  // A named argument's binding or a local value stands for its tree, but a parameter stands for nothing, and keeps its
  // own reference.
  private def argumentKey(tree: tpd.Tree)(using Context): String = {
    val origin = callSites.origin(tree)
    treeKey(if (origin.isEmpty) tree else origin)
  }

  // The summary of a subtree for the expression walk: whether it holds a call and a literal worth naming, and the
  // symbols it refers to that are neither allowed nor defined inside it.
  private case class Shape(call: Boolean, literal: Boolean, free: mutable.Set[Symbol])

  // A candidate kept until its outermost enclosing expression is known: one inside a larger candidate is no site.
  private case class Pending(tree: tpd.Tree, owner: Option[Owner])

  // One post-order walk per unit: each subtree is summarised once, and a node is a candidate when its summary holds a
  // call and a literal and no symbol left free. Only the outermost candidate is recorded, so the parts of one are not.
  private def expressionsIn(tree: tpd.Tree, owner: Option[Owner], skip: Boolean)(using
      Context
  ): (Shape, Vector[Pending]) = tree match {
    case definition: tpd.MemberDef =>
      val symbol = definition.symbol
      val next   = key(symbol).fold(owner)(node => Some(Owner(node, symbol)))
      val hidden = skip || symbol.name.is(DefaultGetterName)
      val parts  = children.of(definition).map(child => expressionsIn(child, next, hidden))
      (member(definition, merged(parts.map(_._1))), parts.flatMap(_._2).toVector)
    // The expansion of an inline call is code the compiler wrote, while the call itself is as the author wrote it.
    case tpd.Inlined(call, bindings, expansion) =>
      val kept   = expressionsIn(call, owner, skip)
      val bound  = bindings.map(expressionsIn(_, owner, skip))
      val hidden = expressionsIn(expansion, owner, skip = true)
      (merged((kept +: bound :+ hidden).map(_._1)), kept._2 ++ bound.flatMap(_._2))
    case _ =>
      val parts = children.of(tree).map(child => expressionsIn(child, owner, skip))
      val shape = node(tree, merged(parts.map(_._1)))
      if (
        !skip && tree.span.exists && !tree.span.isSynthetic && !incomplete(tree) && shape.call && shape.literal &&
        shape.free.forall(symbol => allowed(symbol))
      ) (shape, Vector(Pending(tree, owner)))
      else (shape, parts.flatMap(_._2).toVector)
  }

  private def occurrence(tree: tpd.Tree, owner: Owner)(using Context): Option[Repetitions.Occurrence] =
    nodeOf(owner.symbol).map { info =>
      val position = tree.sourcePos
      val source   = lines.path(position.source.path)
      val line     = lines.line(position)
      Repetitions.Occurrence(
        digest(treeKey(tree)),
        shown(tree),
        info.module,
        info.test,
        owner.node,
        s"$source:$line:${tree.span.point}",
        source,
        line,
        suppressions(owner.symbol)
      )
    }

  // The shapes of the children joined: the largest set takes the others in, so a symbol moves only into a set at least
  // twice its size.
  private def merged(shapes: Seq[Shape]): Shape = {
    val free = shapes.map(_.free).maxByOption(_.size).getOrElse(mutable.Set.empty[Symbol])
    shapes.foreach(shape => if (!(shape.free eq free)) free ++= shape.free)
    Shape(shapes.exists(_.call), shapes.exists(_.literal), free)
  }

  // A subtree's own symbol joins its summary unless it is an allowed one, and the symbols it defines leave it. The
  // subtree's own call or literal is counted here, as the post-order walk visits it once.
  private def node(tree: tpd.Tree, shape: Shape)(using Context): Shape = {
    val counted = tree match {
      case tpd.Apply(_, _)                             => shape.copy(call = true)
      case tpd.Literal(constant) if !trivial(constant) => shape.copy(literal = true)
      case _                                           => shape
    }
    val symbol = tree.symbol
    if (symbol.exists && !allowed(symbol)) counted.free += symbol: Unit
    tree match {
      case tpd.CaseDef(pattern, _, _) =>
        pattern.filterSubTrees(_.isInstanceOf[tpd.Bind]).foreach(bound => counted.free -= bound.symbol)
      case bind @ tpd.Bind(_, _) => counted.free -= bind.symbol
      case block: tpd.Block      =>
        // What a block's statements define is in scope for the rest of it, as the lifted method of a lambda is.
        block.stats.foreach {
          case definition: tpd.MemberDef =>
            counted.free -= definition.symbol
            counted.free.filterInPlace(member => !member.owner.exists || member.owner != definition.symbol)
          case _ => ()
        }
      case _ => ()
    }
    counted
  }

  // The symbols a definition removes from its summary: itself, the parameters it declares, and the locals it owns. A
  // val with no body stays until the method that owns it is reached, so a captured local is still a reference where
  // the capture is written.
  private def member(definition: tpd.MemberDef, shape: Shape)(using Context): Shape = {
    val symbol = definition.symbol
    definition match {
      case value: tpd.ValDef if value.rhs.isEmpty => ()
      case method: tpd.DefDef                     =>
        shape.free -= symbol
        method.paramss.flatten.foreach(parameter => shape.free -= parameter.symbol)
      case other =>
        shape.free -= symbol
        other.symbol.typeParams.foreach(parameter => shape.free -= parameter)
    }
    shape.free.filterInPlace(member => !member.owner.exists || member.owner != symbol)
    shape
  }

  // A method selection that still waits for arguments is not an expression, so the application it belongs to is the
  // only site it can be part of.
  private def incomplete(tree: tpd.Tree)(using Context): Boolean = tree match {
    case _: (tpd.Ident | tpd.Select | tpd.TypeApply) => tree.symbol.is(Flags.Method) && waits(tree.symbol.info)
    case _                                           => false
  }

  @tailrec
  private def waits(info: Type): Boolean = info match {
    case method: MethodType => method.paramInfos.nonEmpty
    case poly: PolyType     => waits(poly.resType)
    case _                  => false
  }

  // Whether a reference to `symbol` from an expression is not one to a local or to a member of the build.
  private def allowed(symbol: Symbol)(using Context): Boolean =
    !symbol.owner.exists || (!symbol.owner.isTerm && nodeOf(symbol).isEmpty)

  // The literals that name nothing worth giving a name to.
  private val TrivialValues: Set[Any] = Set(0, 1, "", true, false)

  private def trivial(constant: Constant): Boolean =
    TrivialValues(constant.value) || constant.tag == Constants.NullTag

  // The source of a tree with its whitespace runs collapsed to one space, as the author wrote it, cut to the length a
  // message shows.
  private def shown(tree: tpd.Tree)(using Context): String = {
    val position = tree.sourcePos
    val text     = if (position.exists) position.source.content() else Array.empty[Char]
    val written  =
      if (position.exists && position.end <= text.length) {
        val source = String(text, position.start, position.end - position.start)
        source.linesIterator.map(_.trim).filter(_.nonEmpty).mkString(" ")
      } else nameOf(tree)
    if (written.length > ShownLength) written.take(ShownLength) + "..." else written
  }

  // A fixed-size name of a tree key, so that the model keeps 64 bits per occurrence rather than the whole key. Two
  // murmur hashes with different seeds make the 64 bits.
  private def digest(key: String): Long = {
    val low  = MurmurHash3.stringHash(key, MurmurHash3.stringSeed).toLong & 0xffffffffL
    val high = MurmurHash3.stringHash(key, MurmurHash3.productSeed).toLong & 0xffffffffL
    (high << 32) | low
  }

  // What a tree is, by the symbols it names and the literals it holds: two copies of one expression written apart share
  // it. A symbol the tree defines itself is numbered in order of first occurrence, so a lambda's parameter counts alike
  // wherever the lambda is written, while a local of the method around it keeps the identity of its own definition.
  private def treeKey(tree: tpd.Tree)(using Context): String = {
    val defined                          = definitions(tree)
    val locals                           = mutable.Map.empty[Symbol, Int]
    def write(current: tpd.Tree): String =
      current.getClass.getSimpleName + named(current, defined, locals) + valued(current) +
        "[" + children.of(current).map(child => write(child)).mkString(",") + "]"
    write(tree)
  }

  // The symbols a tree defines itself: its local values, methods, classes and pattern binders. A val with no body that a
  // method outside the tree owns is a captured local rather than a definition, so it stays a reference.
  private def definitions(tree: tpd.Tree)(using Context): Set[Symbol] = {
    val defined                          = mutable.Set.empty[Symbol]
    val bodiless                         = mutable.Set.empty[Symbol]
    def declare(current: tpd.Tree): Unit = {
      if ((current.isDef || current.isInstanceOf[tpd.Bind]) && current.symbol.exists) {
        defined += current.symbol: Unit
        current match {
          case value: tpd.ValDef if value.rhs.isEmpty => bodiless += current.symbol: Unit
          case _                                      => ()
        }
      }
      children.of(current).foreach(declare(_))
    }
    declare(tree)
    val captured = bodiless.filter(symbol => !symbol.owner.exists || !defined(symbol.owner))
    defined.toSet -- captured
  }

  private def named(
      tree: tpd.Tree,
      defined: Set[Symbol],
      locals: mutable.Map[Symbol, Int]
  )(using Context): String = {
    val symbol = tree match {
      case typeTree: tpd.TypeTree => typeTree.tpe.typeSymbol
      case other                  => other.symbol
    }
    if (!symbol.exists) ""
    else if (defined(symbol)) s"(L${locals.getOrElseUpdate(symbol, locals.size)})"
    else if (!symbol.owner.exists) s"(${symbol.name})"
    else if (symbol.owner.isTerm) s"(${identified(symbol)})"
    else if (symbol.is(Flags.Method)) s"(${symbol.fullName}#${symbol.signature})"
    else s"(${symbol.fullName})"
  }

  private def valued(tree: tpd.Tree): String = tree match {
    case tpd.Literal(constant) => s"=${constant.tag}:${String.valueOf(constant.value)}"
    case _                     => ""
  }
}
