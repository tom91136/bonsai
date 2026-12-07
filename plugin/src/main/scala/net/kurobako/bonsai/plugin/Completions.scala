package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Completions {
  val Checks: Set[Check] = Set(Check.SkippedCompletion)
}

/** Reports a `Deferred#complete` reachable only through the success or error handler of an effect that runs on a fiber
  * of its own, since cancellation never runs those handlers and leaves the waiters of `get` waiting.
  */
private class Completions(checks: Checks)(using Context) extends tpd.TreeTraverser {

  private val Finalisers = Set("guaranteeCase", "bracketCase", "onCancel")
  private val Forking    = Set("start", "background")
  private val Skipping   = Set("handleErrorWith", "redeem")

  private val Message =
    "the deferred is completed only once the effect succeeds or fails, so cancelling its fiber skips the completion and " +
      "leaves get waiters waiting; complete it from onCancel or guaranteeCase"

  private val bindings  = mutable.Map.empty[Symbol, tpd.Tree]
  private val classes   = mutable.Map.empty[Symbol, tpd.TypeDef]
  private val sightings = mutable.Map.empty[(Symbol, String), mutable.ListBuffer[Boolean]]
  private val forking   = mutable.Map.empty[Symbol, Set[String]]
  private val reported  = mutable.Set.empty[tpd.Tree]

  def run(tree: tpd.Tree): Unit = {
    tree.foreachSubTree {
      case value: tpd.ValDef if !value.rhs.isEmpty && immutable(value.symbol) => bindings(value.symbol) = value.rhs
      case definition: tpd.TypeDef if definition.symbol.isClass               => classes(definition.symbol) = definition
      case _                                                                  => ()
    }
    tree.foreachSubTree {
      case application: tpd.Apply if application.symbol.exists && application.symbol.isConstructor =>
        construction(application)
      case _ => ()
    }
    sightings.toList.collect { case ((cls, name), seen) if seen.nonEmpty && seen.forall(identity) => (cls, name) }
      .groupBy(_._1).foreach((cls, names) => forking(cls) = names.map(_._2).toSet)
    traverse(tree)
  }

  override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
    case application @ tpd.Apply(function, List(argument)) =>
      forked(function, argument).foreach(effect => check(resolve(effect)))
      traverseChildren(application)
    case select @ tpd.Select(qualifier, name) if Forking(name.toString) && cats(select.symbol) =>
      check(resolve(qualifier))
      traverseChildren(select)
    case _ => traverseChildren(tree)
  }

  /** The effect `function` runs on a fiber of its own, either because it is passed to `start`, `supervise` or
    * `background`, or because it reaches a constructor parameter that every construction here fills with such a
    * function.
    */
  private def forked(function: tpd.Tree, argument: tpd.Tree)(using Context): Option[tpd.Tree] =
    Calls.selected(function).flatMap { select =>
      val name = select.name.toString
      if (Forking(name)) Option.when(cats(select.symbol))(select.qualifier)
      else if (name == "supervise") Option.when(cats(select.symbol))(argument)
      else if (name == "apply") member(select.qualifier).map(_ => argument)
      else None
    }

  private def member(tree: tpd.Tree)(using Context): Option[String] = {
    val symbol = tree.symbol
    Option.when(symbol.exists && forking.getOrElse(symbol.owner, Set.empty)(symbol.name.toString))(
      symbol.name.toString
    )
  }

  // A construction whose function both starts the effect it is given.
  private def forkingLambda(definition: tpd.DefDef)(using Context): Boolean = {
    val parameters = definition.termParamss.flatten.map(_.symbol)
    parameters.sizeIs == 1 && definition.rhs.existsSubTree {
      case select: tpd.Select =>
        cats(select.symbol) && Forking(select.name.toString) && parameters.contains(select.qualifier.symbol)
      case application: tpd.Apply =>
        cats(application.symbol) && application.symbol.name.toString == "supervise" &&
        application.args.exists(argument => parameters.contains(argument.symbol))
      case _ => false
    }
  }

  private def construction(application: tpd.Apply)(using Context): Unit = {
    val cls = application.symbol.owner
    if (cls.isClass && classes.contains(cls) && Trees.confined(cls.primaryConstructor))
      Calls.arguments(application).zip(Calls.termClauses(cls.primaryConstructor).flatten).foreach {
        (argument, parameter) =>
          sightings.getOrElseUpdate((cls, parameter.name.toString), mutable.ListBuffer.empty) +=
            Calls.lambda(argument).exists(forkingLambda)
      }
  }

  private def check(effect: tpd.Tree)(using Context): Unit =
    if (!finalised(effect))
      completions(effect).foreach { complete =>
        if (!reported(complete)) {
          reported += complete
          checks(Check.SkippedCompletion, Message, complete.srcPos)
        }
      }

  private def finalised(effect: tpd.Tree)(using Context): Boolean =
    effect.existsSubTree {
      case select: tpd.Select => cats(select.symbol) && Finalisers(select.name.toString)
      case _                  => false
    }

  /** The `complete` calls reachable only from the handler of an error-handling call inside `effect`. */
  private def completions(effect: tpd.Tree)(using Context): List[tpd.Tree] = {
    val found = mutable.ListBuffer.empty[tpd.Tree]
    effect.foreachSubTree {
      case application: tpd.Apply =>
        handlers(application).foreach(handler =>
          handler.rhs.foreachSubTree {
            case candidate: tpd.Apply if complete(candidate) => found += candidate
            case _                                           => ()
          }
        )
      case _ => ()
    }
    found.toList
  }

  private def handlers(application: tpd.Apply)(using Context): List[tpd.DefDef] = {
    val method = application.symbol
    if (!cats(method)) Nil
    else
      method.name.toString match {
        case name if Skipping(name)                  => application.args.flatMap(Calls.lambda(_))
        case "flatMap" if attempted(application.fun) => application.args.flatMap(Calls.lambda(_))
        case _                                       => Nil
      }
  }

  private def attempted(function: tpd.Tree)(using Context): Boolean =
    Calls.selected(function).exists(select =>
      select.name.toString == "flatMap" && Calls.selected(select.qualifier).exists(qualifier =>
        cats(qualifier.symbol) && qualifier.name.toString == "attempt"
      )
    )

  private def complete(tree: tpd.Tree)(using Context): Boolean =
    Calls.selected(Calls.unconverted(Calls.peelInlined(tree))).exists { select =>
      val symbol = select.symbol
      cats(symbol) && symbol.name.toString == "complete" && Calls.qualified(symbol.owner).contains("Deferred")
    }

  private def cats(symbol: Symbol)(using Context): Boolean =
    symbol.exists && Calls.qualified(symbol).startsWith("cats.")

  private def resolve(tree: tpd.Tree, seen: Set[Symbol] = Set.empty)(using Context): tpd.Tree = tree match {
    case ident: tpd.Ident if ident.symbol.exists && !seen(ident.symbol) =>
      bindings.get(ident.symbol).map(expression => resolve(expression, seen + ident.symbol)).getOrElse(tree)
    case _ => tree
  }

  private def immutable(symbol: Symbol)(using Context): Boolean =
    symbol.exists && !symbol.is(Flags.Mutable)
}
