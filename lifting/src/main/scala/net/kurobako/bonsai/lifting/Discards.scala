package net.kurobako.bonsai.lifting

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeBounds
import scala.annotation.tailrec

object Discards {

  case class Drop(
      operation: String,
      constructor: String,
      value: Type,
      effect: tpd.Tree,
      attempted: Boolean = false,
      replaceable: Boolean = false
  )

  case class Effect(constructor: String, value: Type)

  private case class Effectful(constructor: String, value: Type, tree: tpd.Tree)

  private val Known     = Set("cats.effect.IO", "cats.effect.SyncIO", "zio.ZIO", "monix.eval.Task")
  private val Combining = Set(">>", "*>", "productR")
  private val Applied   = Combining ++ Set(nme.map.toString, "as", "traverse_")

  def apply(tree: tpd.Tree)(using Context): Option[Drop] = tree match {
    case application @ tpd.Apply(function, _) if !function.tpe.widen.isImplicitMethod => applied(application)
    case select: tpd.Select if select.name.toString == "void"                         => voided(select)
    case _                                                                            => None
  }

  def effectType(tpe: Type)(using Context): Option[Effect] = tpe.widen.dealias match {
    case AppliedType(constructor, args)
        if args.nonEmpty &&
          (constructor.typeSymbol.isAbstractOrParamType && !constructor.typeSymbol.is(Flags.Opaque) &&
            !container(constructor.typeSymbol) || Known(constructor.typeSymbol.fullName.toString)) =>
      Some(Effect(constructor.typeSymbol.name.toString, args.last))
    case _ => None
  }

  /** Whether dropping a value of `tpe` drops a reported failure rather than an ordinary result. */
  def failure(tpe: Type)(using Context): Boolean = {
    val widened = tpe.widen.dealias
    if (widened.derivesFrom(defn.OptionClass))
      widened.baseType(defn.OptionClass).argInfos.headOption.exists(argument =>
        argument <:< defn.ThrowableType && !argument.isRef(defn.NothingClass) && !argument.isRef(defn.NullClass)
      )
    else !raced(widened) && Classes.derives(widened, "scala.util.Either", "scala.util.Try")
  }

  // `Either[Unit, Unit]`, as racing two effects of unit gives, only says which side finished.
  private def raced(tpe: Type)(using Context): Boolean = tpe.widen.dealias match {
    case AppliedType(constructor, sides) =>
      constructor.typeSymbol.fullName.toString == "scala.util.Either" &&
      sides.forall(_.dealias.isRef(defn.UnitClass))
    case _ => false
  }

  private def container(symbol: Symbol)(using Context): Boolean = symbol.info match {
    case bounds: TypeBounds => Classes.derives(bounds.hi.finalResultType, "scala.collection.IterableOnce")
    case _                  => false
  }

  private def applied(application: tpd.Apply)(using Context): Option[Drop] = {
    val function = application.fun
    operation(unwrapImplicits(function)).filter(Applied).flatMap { name =>
      if (name == "traverse_") traversed(application)
      else
        effectCall(function).flatMap(effectful =>
          if (name == nme.map.toString) application.args match {
            case List(argument) => mapped(effectful, argument)
            case _              => None
          }
          else Option.when(Combining(name) || application.args.sizeIs == 1)(drop(name, effectful, function))
        )
    }
  }

  private def voided(select: tpd.Select)(using Context): Option[Drop] =
    effectCall(select).map(drop("void", _, select))

  private def drop(operation: String, effectful: Effectful, function: tpd.Tree)(using Context): Drop =
    Drop(operation, effectful.constructor, effectful.value, effectful.tree, attempted = attempted(function))

  private def mapped(effectful: Effectful, argument: tpd.Tree)(using Context): Option[Drop] = {
    val value = effectful.value.widen.dealias
    Calls.lambda(argument).filter(lambda =>
      !value.isRef(defn.UnitClass) && !value.isRef(defn.NothingClass) && !raced(value) && !lambda.rhs.isEmpty &&
        (lambda.termParamss.flatten match {
          case List(parameter) =>
            !lambda.rhs.existsSubTree {
              case id: tpd.Ident => id.symbol == parameter.symbol
              case _             => false
            }
          case _ => false
        })
    ).map(lambda =>
      Drop(nme.map.toString, effectful.constructor, effectful.value, effectful.tree, replaceable = Pures(lambda.rhs))
    )
  }

  private def traversed(application: tpd.Apply)(using Context): Option[Drop] =
    operation(application.fun).filter(_ == "traverse_").flatMap(name =>
      application.args.headOption.flatMap(Calls.lambda).flatMap(lambda =>
        effectType(lambda.rhs.tpe).map(effect => Drop(name, effect.constructor, effect.value, lambda.rhs))
      )
    )

  @tailrec
  private def unwrapImplicits(current: tpd.Tree)(using Context): tpd.Tree = current match {
    case tpd.Apply(inner: tpd.Apply, _) if inner.tpe.widen.isImplicitMethod => unwrapImplicits(inner)
    case tpd.TypeApply(inner, _)                                            => unwrapImplicits(inner)
    case other                                                              => other
  }

  private def effectful(tree: tpd.Tree)(using Context): Option[Effectful] =
    effectType(tree.tpe).map(effect => Effectful(effect.constructor, effect.value, tree))

  private def unwrapEffect(tree: tpd.Tree)(using Context): Option[Effectful] = {
    val peeled = Calls.peelInlined(tree)
    effectful(peeled).orElse {
      unwrapImplicits(peeled) match {
        case tpd.Apply(wrapper, List(inner))
            if wrapper.symbol.exists &&
              (wrapper.symbol.name.toString.endsWith("Ops") || peeled.tpe.widen.typeSymbol.name.toString == "Ops") =>
          effectful(inner)
        case _ => None
      }
    }
  }

  private def effectCall(function: tpd.Tree)(using Context): Option[Effectful] =
    Calls.selected(function).flatMap(select => unwrapEffect(select.qualifier)).orElse {
      unwrapImplicits(function) match {
        case tpd.Apply(inner, List(receiver))
            if !inner.isInstanceOf[tpd.Apply] && inner.symbol.exists && inner.symbol.is(Flags.ExtensionMethod) =>
          effectful(receiver)
        case _ => None
      }
    }

  private def operation(function: tpd.Tree)(using Context): Option[String] =
    Calls.selected(function).map(_.name.toString).orElse {
      val applied = function.isInstanceOf[tpd.Apply]
      Option.when(applied && function.symbol.exists && function.symbol.is(Flags.ExtensionMethod))(
        function.symbol.name.toString
      )
    }

  // Whether the effect a call is made on comes straight from `attempt`. Dropping that error is swallowing it on
  // purpose, which `discarded-effect-error` reports where it is not a finaliser.
  private def attempted(function: tpd.Tree)(using Context): Boolean = {
    @tailrec
    def named(tree: tpd.Tree): Boolean = unwrapImplicits(Calls.peelInlined(tree)) match {
      case tpd.Apply(wrapper, List(inner))
          if wrapper.symbol.exists &&
            (wrapper.symbol.isOneOf(Flags.GivenOrImplicit) || wrapper.symbol.name.toString.endsWith("Ops")) =>
        named(inner)
      case other => other.symbol.exists && other.symbol.name.toString == "attempt"
    }
    val receiver = Calls.selected(function).map(_.qualifier).orElse(unwrapImplicits(function) match {
      case tpd.Apply(_, List(inner)) => Some(inner)
      case _                         => None
    })
    receiver.exists(named(_))
  }
}
