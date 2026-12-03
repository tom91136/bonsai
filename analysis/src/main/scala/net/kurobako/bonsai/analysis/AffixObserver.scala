package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Constants
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.ConstantType
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private[analysis] object AffixObserver {
  private case class Ends(prefix: Option[String], suffix: Option[String]) {
    def common(other: Ends): Ends =
      Ends(prefix.filter(other.prefix.contains(_)), suffix.filter(other.suffix.contains(_)))
  }

  private val Unknown = Ends(None, None)

  private val Strips = Map(
    "scala.collection.StringOps.stripPrefix" -> Affixes.End.Prefix,
    "scala.collection.StringOps.stripSuffix" -> Affixes.End.Suffix
  )
}

private[analysis] class AffixObserver(symbols: Symbols, lines: Lines) {
  import AffixObserver.*
  import symbols.*

  private val added      = mutable.Map.empty[String, Affixes.Added]
  private val strips     = mutable.ArrayBuffer.empty[Affixes.Strip]
  private val overridden = mutable.Set.empty[String]

  def model: Affixes.Model = Affixes.Model(added.toMap, strips.toVector, overridden.toSet)

  private def memberName(symbol: Symbol)(using Context): String = Keys.signed(symbol, qualifiedName(symbol))

  def declare(symbol: Symbol)(using Context): Unit =
    if (symbol.isTerm && symbol.owner.isClass) overridden ++= symbol.allOverriddenSymbols.map(memberName(_))

  /** Records the literals a method joins to the ends of its result, unless another build may override it. */
  def define(method: Symbol, body: tpd.Tree)(using Context): Unit =
    if (
      method.owner.isClass && method.info.finalResultType.widenDealias.isRef(defn.StringClass) &&
      (method.isEffectivelyFinal || method.owner.is(Flags.Enum) || !exported(method)) && !body.existsSubTree {
        case tpd.Return(_, _) => true
        case _                => false
      }
    )
      ends(body).filter(_ != Unknown).foreach(found =>
        added(memberName(method)) =
          Affixes.Added(Finding.short(qualifiedName(method)), found.prefix, found.suffix)
      )

  def strip(application: tpd.Apply, node: Option[String], enclosing: Option[Symbol], within: Iterable[Symbol])(using
      Context
  ): Unit = application match {
    case tpd.Apply(select @ tpd.Select(receiver, _), List(argument)) if select.symbol.exists =>
      val target = Calls.spine(Calls.unconverted(receiver)).function.symbol
      for {
        end     <- Strips.get(Calls.qualified(select.symbol))
        literal <- constant(argument)
        if target.exists && target.is(Flags.Method) && target.owner.isClass && output(target).isDefined
        key <- node
      } strips += Affixes.Strip(
        memberName(target),
        end,
        literal,
        enclosing.fold(Finding.simple(key))(method => Finding.short(qualifiedName(method))),
        key,
        lines.line(application.sourcePos),
        within.flatMap(suppressions(_)).toSet
      )
    case _ => ()
  }

  private def constant(tree: tpd.Tree)(using Context): Option[String] =
    Calls.peel(tree).tpe.widenTermRefExpr match {
      case ConstantType(value) if value.tag == Constants.StringTag => Some(value.stringValue).filter(_.nonEmpty)
      case _                                                       => None
    }

  // none for a branch that gives no result
  private def ends(tree: tpd.Tree)(using Context): Option[Ends] = tree match {
    case _ if tree.tpe.widenTermRefExpr.isRef(defn.NothingClass) => None
    case tpd.Typed(expression, _)                                => ends(expression)
    case tpd.Block(_, expression)                                => ends(expression)
    case tpd.If(_, yes, no)                                      => shared(List(yes, no))
    case tpd.Match(_, cases)                                     => shared(cases.map(_.body))
    case tpd.Apply(select @ tpd.Select(left, name), List(right))
        if name == nme.PLUS && select.symbol.exists && tree.tpe.widenDealias.isRef(defn.StringClass) =>
      Some(Ends(
        constant(left).orElse(ends(left).flatMap(_.prefix)),
        constant(right).orElse(ends(right).flatMap(_.suffix))
      ))
    case tpd.Apply(select @ tpd.Select(tpd.Apply(_, List(parts)), _), List(arguments))
        if select.symbol.exists && interpolates(select.symbol) && elements(arguments).nonEmpty =>
      val literals = elements(parts).map(constant(_).filterNot(_.contains('\\')))
      Some(Ends(literals.headOption.flatten, literals.lastOption.flatten))
    case _ => Some(Unknown)
  }

  private def shared(branches: List[tpd.Tree])(using Context): Option[Ends] =
    branches.flatMap(ends(_)).reduceOption(_.common(_))

  private def interpolates(method: Symbol)(using Context): Boolean = {
    val name = Calls.qualified(method)
    name == "scala.StringContext.s" || name == "scala.StringContext.raw"
  }

  private def elements(tree: tpd.Tree)(using Context): List[tpd.Tree] = Calls.peel(tree) match {
    case tpd.SeqLiteral(found, _) => found
    case _                        => Nil
  }
}
