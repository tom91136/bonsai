package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Types.MethodType
import dotty.tools.dotc.rewrites.Rewrites.ActionPatch
import net.kurobako.bonsai.lifting.*

private object MethodValues {
  val Checks: Set[Check] = Set(Check.MethodValue)
}

/** Reports a method passed as an argument that the compiler eta expands, so that nothing written shows how many
  * arguments it takes, and writes the placeholders in. A qualifier the expansion evaluates once, and the parameter
  * lists of a curried method, have no placeholder spelling that means the same, so those are only reported.
  */
private class MethodValues(checks: Checks)(using Context) {
  private val text = Edits.source

  def run(tree: tpd.Tree): Unit = tree.foreachSubTree {
    case application: tpd.Apply => application.args.foreach(argument(_))
    case _                      => ()
  }

  private def argument(tree: tpd.Tree): Unit = tree match {
    case tpd.NamedArg(_, value)                 => argument(value)
    case tpd.Typed(value, _)                    => argument(value)
    case tpd.SeqLiteral(values, _)              => values.foreach(argument(_))
    case tpd.Block((_: tpd.ValDef) :: _, value) => expansion(value).foreach(report(_, Nil))
    case value                                  => expansion(value).foreach(found => report(found, placeholders(found)))
  }

  private case class Expansion(reference: tpd.DefDef, arity: Int, curried: Boolean)

  // A function the compiler writes spans the reference it expands, whereas a written one adds syntax around the call.
  private def expansion(tree: tpd.Tree): Option[Expansion] = Calls.lambda(tree).flatMap { function =>
    val parameters = function.termParamss.flatten
    if (parameters.isEmpty) None
    else
      applied(function.rhs) match {
        case Some(application)
            if application.args.map(Calls.peel(_).symbol) == parameters.map(_.symbol) &&
              covers(application.fun, function) && !Calls.identity(application.symbol) =>
          Some(Expansion(function, parameters.size, curried = false))
        case _ => expansion(function.rhs).map(inner => Expansion(function, inner.arity, curried = true))
      }
  }

  // an empty span marks a conversion supplied as an implicit argument, where nothing was written
  private def covers(tree: tpd.Tree, function: tpd.DefDef): Boolean =
    tree.span.exists && !tree.span.isZeroExtent && tree.span.start == function.span.start &&
      tree.span.end == function.span.end

  // The application in the body of a function that takes its arguments, past any the compiler supplies.
  @annotation.tailrec
  private def applied(body: tpd.Tree): Option[tpd.Apply] = Calls.peelInlined(body) match {
    case application @ tpd.Apply(function, _) =>
      function.tpe.widen match {
        case method: MethodType if method.isImplicitMethod => applied(function)
        case _                                             => Some(application)
      }
    case _ => None
  }

  private def placeholders(found: Expansion): List[ActionPatch] = {
    val span = found.reference.span
    if (found.curried || !span.exists) Nil
    else {
      val written = List.fill(found.arity)("_").mkString("(", ", ", ")")
      val before  = text.lastIndexWhere(!_.isWhitespace, span.start - 1)
      // an infix operand needs parentheses, or the placeholders would take the whole expression
      if (before >= 0 && "({,=".contains(text.charAt(before))) List(Edits.insert(span.end, written))
      else List(Edits.insert(span.start, "("), Edits.insert(span.end, written + ")"))
    }
  }

  private def report(found: Expansion, fix: List[ActionPatch]): Unit =
    checks(
      Check.MethodValue,
      "write an explicit lambda or placeholder application so the method value's arity is visible",
      found.reference.srcPos,
      fix
    )
}
