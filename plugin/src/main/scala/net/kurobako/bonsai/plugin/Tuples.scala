package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.config.Properties
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.util.Spans.Span
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Tuples {
  val Checks: Set[Check] = Set(Check.UniformTuple, Check.WideTuple)
}

private class Tuples(checks: Checks)(using Context) {
  private val namedTuples = Properties.versionNumberString.split('.')(1).toInt >= 7
  private val reported    = mutable.Set.empty[Span]

  def run(tree: tpd.Tree): Unit = Walker(local = false).traverse(tree)

  private class Walker(local: Boolean) extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case definition: tpd.DefDef if Trees.synthesised(definition) => ()
      case definition: tpd.DefDef                                  =>
        val public     = publicSignature(definition.symbol)
        val parameters = definition.termParamss.flatten.filter(parameter => !public || contextual(parameter))
        val result     = if (public) Nil else List(definition.tpt)
        val signature  = definition.leadingTypeParams.map(_.rhs) ++ parameters.map(_.tpt) ++ result
        member(definition.symbol, signature, definition.rhs)
      case definition: tpd.ValDef if definition.symbol.is(Flags.ParamAccessor) => ()
      case definition: tpd.ValDef  => member(definition.symbol, List(definition.tpt), definition.rhs)
      case definition: tpd.TypeDef =>
        definition.rhs match {
          case template: tpd.Template =>
            val inner = Walker(local || hidden(definition.symbol))
            template.parents.foreach(inner.traverse(_))
            traverse(template.constr)
            template.body.foreach(traverse(_))
          case alias => member(definition.symbol, List(alias), tpd.EmptyTree)
        }
      case definition: tpd.CaseDef =>
        traverse(definition.guard)
        traverse(definition.body)
      case _: tpd.MatchTypeTree             => ()
      case application: tpd.AppliedTypeTree =>
        val constructor = application.tpt.tpe.typeSymbol
        if (!computation(constructor)) {
          if (
            defn.isTupleClass(constructor) && application.args.sizeIs >= 3 && Trees.real(application) &&
            !application.span.isSynthetic
          ) report(application)
          traverseChildren(application)
        }
      case other => traverseChildren(other)
    }

    private def member(symbol: Symbol, signatures: List[tpd.Tree], body: tpd.Tree)(using Context): Unit = {
      if (!symbol.allOverriddenSymbols.hasNext) signatures.foreach(Walker(local || hidden(symbol)).traverse(_))
      Walker(local = true).traverse(body)
    }

    private def report(application: tpd.AppliedTypeTree)(using Context): Unit =
      if (reported.add(application.span)) {
        val types = application.args.map(_.tpe.dealiasKeepOpaques)
        tally(types).find(_._2 >= 3) match {
          case Some((element, count)) => checks(Check.UniformTuple, uniform(element, count), application.srcPos)
          case None                   => checks(Check.WideTuple, wide(types.size), application.srcPos)
        }
      }

    private def tally(types: List[Type])(using Context): Vector[(Type, Int)] =
      types.foldLeft(Vector.empty[(Type, Int)]) { (groups, element) =>
        if (groups.exists { case (representative, _) => same(representative, element) })
          groups.map { case (representative, count) =>
            (representative, if (same(representative, element)) count + 1 else count)
          }
        else groups :+ (element -> 1)
      }

    private def uniform(element: Type, count: Int)(using Context): String =
      s"$count elements of this tuple have type ${element.show}, so swapping two of them still compiles; " +
        s"use $fix so each part has a name"

    private def wide(arity: Int): String =
      s"this tuple of $arity elements names its parts by position only; use $fix so each part has a name"

    private def fix: String = if (local && namedTuples) "a named tuple" else "a case class"
  }

  private def computation(constructor: Symbol)(using Context): Boolean = {
    val name = Calls.qualified(constructor)
    name == "scala.*:" || name.startsWith("scala.Tuple.") || name.startsWith("scala.NamedTuple.")
  }

  private def hidden(symbol: Symbol)(using Context): Boolean =
    symbol.owner.isTerm || symbol.is(Flags.Private) && !symbol.owner.is(Flags.Package) ||
      symbol.owner.isClass && !symbol.owner.is(Flags.Package) && hidden(symbol.owner)

  private def publicSignature(symbol: Symbol)(using Context): Boolean =
    if (symbol.isConstructor) symbol.owner.is(Flags.Case) && exposed(symbol) && exposed(symbol.owner)
    else exposed(symbol)

  private def exposed(symbol: Symbol)(using Context): Boolean =
    !symbol.isOneOf(Flags.Private | Flags.Protected) && !symbol.privateWithin.exists && reachable(symbol.owner)

  private def reachable(owner: Symbol)(using Context): Boolean =
    owner.is(Flags.Package) ||
      owner.isClass && !owner.is(Flags.Private) && !owner.privateWithin.exists && reachable(owner.owner)

  private def contextual(parameter: tpd.ValDef)(using Context): Boolean =
    parameter.symbol.isOneOf(Flags.Given | Flags.Implicit)

  private def same(left: Type, right: Type)(using Context): Boolean = {
    val l = left.dealiasKeepOpaques
    val r = right.dealiasKeepOpaques
    if (opaque(l) || opaque(r)) l.typeSymbol == r.typeSymbol
    else if (l.argInfos.nonEmpty) l.typeSymbol == r.typeSymbol && l.argInfos.corresponds(r.argInfos)(same(_, _))
    else l =:= r
  }

  private def opaque(tpe: Type)(using Context): Boolean = tpe.typeSymbol.is(Flags.Opaque)
}
