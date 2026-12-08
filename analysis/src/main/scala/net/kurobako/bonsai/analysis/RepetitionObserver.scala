package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

// Collects the constructions of each unit, one walk per unit.
private[analysis] class RepetitionObserver(symbols: Symbols, callSites: CallSites, lines: Lines)(using Context) {
  import symbols.*

  private case class Owner(symbol: Symbol)

  private val constructions = mutable.ArrayBuffer.empty[Repetitions.Construction]
  private val children      = Children()

  def model: Repetitions.Model = Repetitions.Model(constructions.toVector)

  def observe(tree: tpd.Tree)(using Context): Unit = constructionsIn(tree, None)

  private def constructionsIn(tree: tpd.Tree, owner: Option[Owner])(using Context): Unit = tree match {
    case definition: tpd.MemberDef =>
      val next = key(definition.symbol).fold(owner)(_ => Some(Owner(definition.symbol)))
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
      if (current.isDef || current.isInstanceOf[tpd.Bind]) {
        defined += current.symbol: Unit
        current match {
          case value: tpd.ValDef if value.rhs.isEmpty => bodiless += current.symbol: Unit
          case _                                      => ()
        }
      }
      children.of(current).foreach(declare(_))
    }
    declare(tree)
    (defined -- bodiless.filterNot(symbol => defined(symbol.owner))).toSet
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
    else if (symbol.owner.isTerm) s"(${identified(symbol)})"
    else if (symbol.is(Flags.Method)) s"(${symbol.fullName}#${symbol.signature})"
    else s"(${symbol.fullName})"
  }

  private def valued(tree: tpd.Tree): String = tree match {
    case tpd.Literal(constant) => s"=${constant.tag}:${String.valueOf(constant.value)}"
    case _                     => ""
  }
}
