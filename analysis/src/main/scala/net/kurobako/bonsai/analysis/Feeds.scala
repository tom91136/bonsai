package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private[analysis] object Feeds {

  // the library operations that keep a value in their result, which leaves out those that hand it to other code
  private val Passing = Vector(
    "scala.",
    "java.lang.Object.",
    "java.lang.String.",
    "java.lang.Math.",
    "java.lang.Integer.",
    "java.lang.Long.",
    "java.lang.Double.",
    "java.math.",
    "java.time."
  )

  private val Escaping = Vector(
    "scala.Function",
    "scala.PartialFunction.",
    "scala.collection.mutable.",
    "scala.collection.concurrent.",
    "scala.concurrent.",
    "scala.sys.",
    "scala.io."
  )
}

/** The reads of a field that only compute the value a copy or construction of its class gives that field again, which
  * leave it unread.
  */
private[analysis] class Feeds(callSites: CallSites) {
  import Feeds.*

  private val found = mutable.HashMap.empty[tpd.Tree, Set[Symbol]]

  /** The fields that `tree` only passes on to their own next values. */
  def of(tree: tpd.Tree): Set[Symbol] = found.getOrElse(tree, Set.empty)

  /** Records the reads that feed the arguments of a construction, which a block holds where it binds them first. */
  def observe(tree: tpd.Tree)(using Context): Unit = tree match {
    case application: tpd.Apply            => constructed(application, Map.empty)
    case tpd.Block(statements, expression) =>
      Calls.peel(expression) match {
        case application: tpd.Apply =>
          val bound = statements.collect {
            case value: tpd.ValDef if value.symbol.is(Flags.Synthetic) => value.symbol -> value.rhs
          }.toMap
          constructed(application, bound)
        case _ => ()
      }
    case _ => ()
  }

  private def constructed(application: tpd.Apply, bound: Map[Symbol, tpd.Tree])(using Context): Unit = {
    val cls   = callSites.constructs(application.symbol)
    val first = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (cls.exists && cls.is(Flags.CaseClass) && first.exists(_ eq application)) {
      val accessors = cls.info.decls.toList.filter(_.is(Flags.ParamAccessor)).map(field => field.name -> field).toMap
      Calls.termClauses(cls.primaryConstructor).headOption.getOrElse(Nil).zip(application.args).foreach(
        (parameter, argument) => accessors.get(parameter.name).foreach(follow(argument, _, bound, Nil))
      )
    }
  }

  // every tree on the way to a read names the field in its type, so each of them is marked
  private def follow(tree: tpd.Tree, field: Symbol, bound: Map[Symbol, tpd.Tree], path: List[tpd.Tree])(using
      Context
  ): Unit = {
    val here = tree :: path
    tree match {
      case reference: (tpd.Ident | tpd.Select) if reference.symbol == field =>
        here.foreach(step => found(step) = of(step) + field)
      case reference: tpd.Ident if bound.contains(reference.symbol) =>
        follow(bound(reference.symbol), field, bound, here)
      case _ => parts(tree).foreach(follow(_, field, bound, here))
    }
  }

  // The parts of an expression whose values go nowhere but into its own. A condition or selector is one only where
  // nothing it chooses between has an effect.
  private def parts(tree: tpd.Tree)(using Context): List[tpd.Tree] = tree match {
    case tpd.NamedArg(_, argument)                                   => List(argument)
    case tpd.Typed(expression, _)                                    => List(expression)
    case tpd.Inlined(_, Nil, expansion)                              => List(expansion)
    case tpd.Block(List(function: tpd.DefDef), tpd.Closure(_, _, _)) => List(function.rhs)
    case tpd.Block(_, expression)                                    => List(expression)
    case tpd.If(condition, yes, no)                                  =>
      if (pure(tree)) List(condition, yes, no) else List(yes, no)
    case tpd.Match(selector, cases)  => Option.when(pure(tree))(selector).toList ++ cases.map(_.body)
    case tpd.SeqLiteral(elements, _) => elements
    case tpd.TypeApply(function, _)  => List(function)
    case tpd.Apply(function, arguments) if applies(tree.symbol, arguments) => function :: arguments
    case tpd.Select(qualifier, _) if passes(tree.symbol)                   => List(qualifier)
    case _                                                                 => Nil
  }

  private def passes(symbol: Symbol)(using Context): Boolean =
    symbol.exists &&
      (!symbol.is(Flags.Method) || symbol.name.is(DefaultGetterName) || {
        val cls = callSites.constructs(symbol)
        cls.exists && cls.is(Flags.CaseClass)
      } || {
        val name = Calls.qualified(symbol)
        Passing.exists(name.startsWith(_)) && !Escaping.exists(name.startsWith(_)) &&
        symbol.info.finalResultType.classSymbol != defn.UnitClass
      })

  private def applies(method: Symbol, arguments: List[tpd.Tree])(using Context): Boolean =
    passes(method) && arguments.forall(argument =>
      Calls.lambda(argument) match {
        case Some(function) => pure(function.rhs)
        case None           => !defn.isFunctionType(argument.tpe.widenDealias)
      }
    )

  private def pure(tree: tpd.Tree)(using Context): Boolean = tree match {
    case tpd.Literal(_) | tpd.This(_) | tpd.New(_) => true
    case reference: tpd.Ident                      => passes(reference.symbol)
    case tpd.Select(qualifier, _)                  => passes(tree.symbol) && pure(qualifier)
    case tpd.TypeApply(function, _)                => pure(function)
    case tpd.Apply(function, arguments)            =>
      applies(tree.symbol, arguments) && pure(function) && arguments.forall(pure(_))
    case tpd.Block(List(function: tpd.DefDef), tpd.Closure(_, _, _)) => pure(function.rhs)
    case tpd.Block(statements, expression)                           =>
      statements.forall {
        case value: tpd.ValDef => !value.symbol.is(Flags.Mutable) && pure(value.rhs)
        case _                 => false
      } && pure(expression)
    case tpd.If(condition, yes, no) => pure(condition) && pure(yes) && pure(no)
    case tpd.Match(selector, cases) =>
      pure(selector) && cases.forall(found => (found.guard.isEmpty || pure(found.guard)) && pure(found.body))
    case tpd.Typed(expression, _)     => pure(expression)
    case tpd.NamedArg(_, argument)    => pure(argument)
    case tpd.Inlined(_, Nil, content) => pure(content)
    case tpd.SeqLiteral(elements, _)  => elements.forall(pure(_))
    case _                            => false
  }
}
