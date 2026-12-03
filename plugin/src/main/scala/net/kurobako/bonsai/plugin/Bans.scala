package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Contexts.ctx
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.util.Spans.Span
import dotty.tools.dotc.util.SrcPos
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Bans {
  val Checks: Set[Check] = Set(Check.AnonymousAllocation, Check.AsInstanceOf, Check.AsInstanceOfMatchable)
}

/** Reports the anonymous allocations and `asInstanceOf` casts the source writes, except those of Scala.js types, whose
  * traits are only instantiated anonymously and whose values only a cast can type.
  */
private class Bans(checks: Checks)(using Context) {
  private val JsAny    = Classes.named("scala.scalajs.js.Any")
  private val reported = mutable.Set.empty[Span]

  def run(tree: tpd.Tree): Unit = tree.foreachSubTree {
    case block @ tpd.Block(List(definition: tpd.TypeDef), _) if definition.symbol.isAnonymousClass =>
      if (writes(block.span, "new") && !facade(definition.symbol.typeRef))
        report(
          Check.AnonymousAllocation,
          "replace the anonymous allocation with a named implementation or a function value",
          block.span,
          block.srcPos
        )
    case tpd.TypeApply(select: tpd.Select, List(target)) if select.symbol == defn.Any_asInstanceOf =>
      if (writes(select.nameSpan, "asInstanceOf") && !facade(target.tpe)) cast(select, target.tpe)
    case _ => ()
  }

  private def cast(select: tpd.Select, target: Type): Unit = {
    val position = select.source.atSpan(select.nameSpan)
    if (target.existsPart(_.typeSymbol == defn.MatchableClass))
      report(
        Check.AsInstanceOfMatchable,
        "asInstanceOf[Matchable] is used here to enable pattern matching on Any, use the .asMatchable extension " +
          "method instead",
        select.nameSpan,
        position
      )
    else
      report(
        Check.AsInstanceOf,
        "asInstanceOf casts are disabled, use pattern matching instead",
        select.nameSpan,
        position
      )
  }

  private def facade(tpe: Type): Boolean = JsAny.exists && tpe.dealias.classSymbol.derivesFrom(JsAny)

  // Whether the source spells `word` where the span starts, which it does not for what the compiler adds. The span of a
  // desugared anonymous class is synthetic although the source writes it, so only the text tells.
  private def writes(span: Span, word: String): Boolean = span.exists && {
    val content = ctx.compilationUnit.source.content
    content.slice(span.start, span.start + word.length).mkString == word
  }

  // An inline method expanded in its own file repeats the positions of its body.
  private def report(check: Check, message: String, span: Span, position: SrcPos): Unit =
    if (reported.add(span)) checks(check, message, position)
}
