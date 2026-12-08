package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import net.kurobako.bonsai.lifting.*

private object Releases {
  val Checks: Set[Check] = Set(Check.DroppedFinaliser)
}

// Reports a call of `Resource#allocated` whose release action is lost: when only the first component of its pair is
// projected, the second component is bound to a wildcard, or the pair is dropped after the allocation has run.
private class Releases(checks: Checks)(using Context) extends tpd.TreeTraverser {

  private val Unwrapping = Set("run", "unsafeRunSync", "unsafeRunTimed")
  private val Binding    = Set("map", "flatMap", "foreach")

  def run(tree: tpd.Tree): Unit = traverse(tree)

  override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
    case select @ tpd.Select(qualifier, name) if name.toString == "_1" =>
      allocated(qualifier).foreach(call => report(call))
      traverseChildren(select)
    case matched @ tpd.Match(scrutinee, cases) =>
      if (cases.exists(clause => pairWildcard(clause.pat))) allocated(scrutinee).foreach(call => report(call))
      traverseChildren(matched)
    case application @ tpd.Apply(function, List(argument)) if bound(function, argument) =>
      Calls.selected(function).flatMap(select => allocated(select.qualifier)).foreach(call => report(call))
      traverseChildren(application)
    case block @ tpd.Block(statements, _) =>
      statements.foreach {
        case statement if !statement.isInstanceOf[tpd.DefTree] && !statement.tpe.widen.isRef(defn.UnitClass) =>
          allocated(statement).foreach(call => report(call))
        case _ => ()
      }
      traverseChildren(block)
    case _ => traverseChildren(tree)
  }

  // Whether `function` is a call on the pair `allocated` returns whose lambda destructures the second component to a
  // wildcard, as `for ((value, _) <- resource.allocated)` does.
  private def bound(function: tpd.Tree, argument: tpd.Tree)(using Context): Boolean =
    Calls.selected(function).exists { select =>
      Binding(select.name.toString) && allocated(select.qualifier).isDefined && Calls.lambda(argument).exists {
        definition =>
          definition.termParamss.flatten match {
            case List(parameter) =>
              definition.rhs match {
                case tpd.Match(selector, cases) =>
                  selector.symbol == parameter.symbol && cases.exists(clause => pairWildcard(clause.pat))
                case _ => false
              }
            case _ => false
          }
      }
    }

  @annotation.tailrec
  private def pairWildcard(pattern: tpd.Tree, held: Boolean = false)(using Context): Boolean = pattern match {
    case tpd.Typed(inner, _)                                       => pairWildcard(inner, held)
    case tpd.Bind(name, inner)                                     => pairWildcard(inner, held || name != nme.WILDCARD)
    case tpd.UnApply(function, _, patterns) if patterns.sizeIs > 1 =>
      val method = function.symbol
      method.exists && method.name.toString == "unapply" && defn.isTupleClass(method.owner.linkedClass) &&
      wildcard(patterns(1)) && !(held && patterns.forall(wildcard))
    case _ => false
  }

  @annotation.tailrec
  private def wildcard(pattern: tpd.Tree)(using Context): Boolean = pattern match {
    case tpd.Ident(name)     => name == nme.WILDCARD
    case tpd.Typed(inner, _) => wildcard(inner)
    case _                   => false
  }

  // The `allocated` call whose pair `tree` yields, through an effect's run method and implicit arguments only.
  private def allocated(tree: tpd.Tree)(using Context): Option[tpd.Tree] = {
    val bare = Calls.unconverted(Calls.peelInlined(tree))
    Calls.selected(bare).filter(select => resource(select.symbol)).orElse {
      bare match {
        case select: tpd.Select if Unwrapping(select.name.toString)        => allocated(select.qualifier)
        case tpd.Apply(function, _) if function.tpe.widen.isImplicitMethod => allocated(function)
        case tpd.Apply(function, List(argument))
            if function.symbol.exists && function.symbol.is(Flags.ExtensionMethod) &&
              Unwrapping(function.symbol.name.toString) =>
          allocated(argument)
        case tpd.Apply(function, Nil) => allocated(function)
        case tpd.TypeApply(inner, _)  => allocated(inner)
        case _                        => None
      }
    }
  }

  private def resource(symbol: Symbol)(using Context): Boolean = {
    val owner = Calls.qualified(Calls.owner(symbol))
    Calls.qualified(symbol).startsWith("cats.") && symbol.name.toString == "allocated" &&
    (owner == "cats.effect.Resource" || owner == "cats.effect.kernel.Resource")
  }

  private def report(call: tpd.Tree): Unit =
    checks(
      Check.DroppedFinaliser,
      "allocated drops its release action, so the resource is never released; keep the pair and run the release, or " +
        "open the resource with use",
      call.srcPos
    )
}
