package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.MethodicType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeBounds
import net.kurobako.bonsai.effects.*
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable

private object Effects {
  val Checks: Set[Check] = Set(Check.EagerEffect, Check.DiscardedEffectValue)
}

// Reports side effects a method returning an effect performs when it is called rather than when the effect runs, so
// running the effect again, or discarding it, neither repeats nor skips them. An effect is a value of an abstract type
// constructor, as in tagless final code, or of a known effect type; an opaque type is abstract only outside its scope,
// and a type constructor bounded by a collection, as in `T[X] <: Iterable[X]`, holds values rather than effects. The
// effects of calls are those the analysis infers, from the same axioms; calls returning `Unit` that nothing describes
// as pure are side effects by definition, and methods of the unit that perform side effects pass them on to their
// callers.
private class Effects(checks: Checks)(using Context) {
  // A side effect, described, or a call to a method of the unit that may perform some.
  private case class Site(tree: tpd.Tree, effect: Either[Symbol, String])

  private val Known = Set("cats.effect.IO", "cats.effect.SyncIO", "zio.ZIO", "monix.eval.Task")
  // Reading is no side effect, and a call that may do anything is one only where its result is dropped.
  private val Eager   = Set(Kind.Writes, Kind.Output, Kind.Random)
  private val Dropped = Set(Kind.Reads, Kind.Unknown)
  private val axioms  = Calls()

  def run(tree: tpd.Tree): Unit = {
    val methods = tree.filterSubTrees {
      case definition: tpd.DefDef => !definition.symbol.is(Flags.Synthetic) && !definition.rhs.isEmpty
      case _                      => false
    }.collect { case definition: tpd.DefDef => definition.symbol -> definition }.toMap
    val sites = methods.view.mapValues { definition =>
      val walker = Sites(methods.contains)
      walker.traverse(definition.rhs)
      walker.found.toList
    }.toMap
    val causes = mutable.Map.empty[Symbol, Option[String]]
    // A method returning an effect only describes its callee's effects, and a recursive call adds none.
    def cause(method: Symbol): Option[String] = causes.getOrElse(
      method, {
        causes(method) = None
        val found =
          if (effect(methods(method)).isDefined) None
          else sites(method).view.flatMap(describe(_)).headOption
        causes(method) = found
        found
      }
    )
    def describe(site: Site): Option[String] =
      site.effect.fold(callee => cause(callee).map(inner => s"calls ${callee.name}, which $inner"), Some(_))
    methods.values.foreach(definition =>
      effect(definition).foreach(constructor =>
        sites(definition.symbol).foreach(site =>
          describe(site).foreach(effect =>
            checks(
              Check.EagerEffect,
              s"${definition.name} returns $constructor but $effect when called, not when the $constructor runs; " +
                "suspend it in the effect",
              site.tree.srcPos
            )
          )
        )
      )
    )
    Discarded().traverse(tree)
  }

  private def effect(definition: tpd.DefDef): Option[String] = effectType(definition.tpt.tpe).map(_._1)

  private def effectType(tpe: Type): Option[(String, Type)] = tpe.widen.dealias match {
    case AppliedType(constructor, args)
        if args.nonEmpty &&
          (constructor.typeSymbol.isAbstractOrParamType && !constructor.typeSymbol.is(Flags.Opaque) &&
            !container(constructor.typeSymbol) || Known(constructor.typeSymbol.fullName.toString)) =>
      Some((constructor.typeSymbol.name.toString, args.last))
    case _ => None
  }

  @annotation.tailrec
  private def unwrapImplicits(current: tpd.Tree): tpd.Tree = current match {
    case tpd.Apply(inner: tpd.Apply, _) if inner.tpe.widen.isImplicitMethod => unwrapImplicits(inner)
    case tpd.TypeApply(inner, _)                                            => unwrapImplicits(inner)
    case other                                                              => other
  }

  private def unwrapEffect(tree: tpd.Tree): Option[(String, Type)] = {
    val peeled = Calls.peelInlined(tree)
    effectType(peeled.tpe).orElse {
      unwrapImplicits(peeled) match {
        case tpd.Apply(wrapper, List(inner))
            if wrapper.symbol.exists &&
              (wrapper.symbol.name.toString.endsWith("Ops") || peeled.tpe.widen.typeSymbol.name.toString == "Ops") =>
          effectType(inner.tpe)
        case _ => None
      }
    }
  }

  private val Combining   = Set(">>", "*>", "productR")
  private val Suppression = "@SuppressWarnings(Array(\"bonsai:discarded-effect-value\"))"

  private def effectCall(function: tpd.Tree): Option[(String, String, Type)] =
    Calls.selected(function)
      .flatMap(select =>
        unwrapEffect(select.qualifier).map((constructor, value) => (select.name.toString, constructor, value))
      )
      .orElse {
        unwrapImplicits(function) match {
          case tpd.Apply(inner, List(receiver))
              if !inner.isInstanceOf[tpd.Apply] && inner.symbol.exists && inner.symbol.is(Flags.ExtensionMethod) =>
            effectType(receiver.tpe).map((constructor, value) => (inner.symbol.name.toString, constructor, value))
          case _ => None
        }
      }

  private def mappedEffect(function: tpd.Tree): Option[(String, Type)] =
    effectCall(function).collect {
      case (name, constructor, value) if name == nme.map.toString => (constructor, value)
    }

  private def operation(function: tpd.Tree): Option[String] =
    Calls.selected(function).map(_.name.toString).orElse {
      val applied = function.isInstanceOf[tpd.Apply]
      Option.when(applied && function.symbol.exists && function.symbol.is(Flags.ExtensionMethod))(
        function.symbol.name.toString
      )
    }

  // Whether the effect a call is made on comes straight from `attempt`. Dropping that error is swallowing it on
  // purpose, which `discarded-effect-error` reports where it is not a finaliser.
  private def attempted(function: tpd.Tree): Boolean = {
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

  // Whether dropping a value of `tpe` drops a reported failure rather than an ordinary result.
  private def failure(tpe: Type)(using Context): Boolean = {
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

  private class Discarded extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case definition: tpd.DefDef if Trees.synthesised(definition) =>
        ()
      case application @ tpd.Apply(function, arguments)
          if Trees.real(application) && !function.tpe.widen.isImplicitMethod =>
        ignored(application, function, arguments)
        combined(application, function)
        replaced(application, function)
        traversed(application, function)
        traverseChildren(tree)
      case select: tpd.Select if Trees.real(select) && select.name.toString == "void" =>
        voided(select)
        traverseChildren(tree)
      case _ => traverseChildren(tree)
    }

    private def ignored(application: tpd.Apply, function: tpd.Tree, arguments: List[tpd.Tree]): Unit =
      arguments match {
        case List(argument) =>
          mappedEffect(function).filter((_, value) =>
            !value.widen.dealias.isRef(defn.UnitClass) && !value.widen.dealias.isRef(defn.NothingClass) && !raced(value)
          ).foreach { (constructor, value) =>
            Calls.lambda(argument).foreach { lambda =>
              lambda.termParamss.flatten match {
                case List(parameter)
                    if !lambda.rhs.isEmpty && !lambda.rhs.existsSubTree {
                      case id: tpd.Ident => id.symbol == parameter.symbol
                      case _             => false
                    } =>
                  val message =
                    if (failure(value))
                      Some(
                        s"map over $constructor ignores its ${value.widen.show}; handle the error instead of " +
                          "replacing it"
                      )
                    else
                      // `.as` evaluates its argument before the effect runs
                      Option.when(Pures(lambda.rhs))(
                        s"map over $constructor ignores its argument; use .as(...) to replace the value or drop the " +
                          "effect"
                      )
                  message.foreach(checks(Check.DiscardedEffectValue, _, application.srcPos))
                case _ => ()
              }
            }
          }
        case _ => ()
      }

    private def dropped(function: tpd.Tree, accepted: String => Boolean): Option[(String, String, Type)] =
      effectCall(function).filter((operation, _, value) =>
        accepted(operation) && failure(value) && !attempted(function)
      )

    private def combined(application: tpd.Apply, function: tpd.Tree): Unit =
      dropped(function, Combining).foreach((operation, constructor, value) =>
        report(application, operation, constructor, value)
      )

    private def replaced(application: tpd.Apply, function: tpd.Tree): Unit =
      if (application.args.sizeIs == 1)
        dropped(function, _ == "as").foreach((operation, constructor, value) =>
          report(application, operation, constructor, value)
        )

    private def voided(select: tpd.Select): Unit =
      dropped(select, _ == "void").foreach((operation, constructor, value) =>
        report(select, operation, constructor, value)
      )

    private def traversed(application: tpd.Apply, function: tpd.Tree): Unit =
      operation(function).filter(_ == "traverse_").foreach { _ =>
        application.args.headOption.flatMap(Calls.lambda).flatMap(lambda => effectType(lambda.rhs.tpe))
          .filter((_, value) => failure(value))
          .foreach((constructor, value) => report(application, "traverse_", constructor, value))
      }

    private def report(tree: tpd.Tree, operation: String, constructor: String, value: Type): Unit =
      checks(
        Check.DiscardedEffectValue,
        s"$operation over $constructor drops ${value.widen.show}; handle the error or mark a best-effort call with " +
          Suppression,
        tree.srcPos
      )
  }

  private def container(symbol: Symbol): Boolean = symbol.info match {
    case bounds: TypeBounds => Classes.derives(bounds.hi.finalResultType, "scala.collection.IterableOnce")
    case _                  => false
  }

  // The side effects and calls to methods of the unit that run when a definition is called: not those in nested
  // definitions, in functions that run later, or in arguments passed by name.
  private class Sites(unit: Symbol => Boolean) extends tpd.TreeTraverser {
    val found: mutable.ListBuffer[Site] = mutable.ListBuffer.empty

    // Locals holding a value the method allocated, which mutating is invisible to its callers.
    private val allocated = mutable.Set.empty[Symbol]

    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case _: tpd.DefDef | _: tpd.TypeDef                   => ()
      case value: tpd.ValDef if value.symbol.is(Flags.Lazy) => ()
      case value: tpd.ValDef                                =>
        val symbol = value.symbol
        if (
          symbol.exists && !symbol.owner.isClass && !symbol.is(Flags.Mutable) && Calls.allocates(value.rhs, allocated)
        )
          allocated += symbol
        traverseChildren(tree)
      case tpd.Assign(target, value) =>
        val symbol = target.symbol
        if (symbol.exists && symbol.owner.isClass)
          Calls.field(target, Kind.Writes, "", allocated).foreach(_ =>
            found += Site(tree, Right(s"assigns ${symbol.name}"))
          )
        traverse(value)
      case application @ tpd.Apply(function, arguments) =>
        call(application)
        traverse(function)
        val parameters = Trees.parameters(application)
        val eager      = Trees.eager(function)
        arguments.zipWithIndex.foreach((argument, index) =>
          Calls.lambda(argument) match {
            case Some(lambda) => if (eager) traverse(lambda.rhs)
            case None         => if (eager || !parameters.lift(index).exists(Trees.byName(_))) traverse(argument)
          }
        )
      case _ => traverseChildren(tree)
    }

    private def call(application: tpd.Apply): Unit = {
      val symbol   = application.fun.symbol
      val receiver = Calls.selected(application.fun).map(_.qualifier)
      if (symbol.exists && !symbol.isConstructor && !application.tpe.widen.isInstanceOf[MethodicType])
        if (unit(symbol)) found += Site(application, Left(symbol))
        else effects(application, symbol, receiver).foreach(kind =>
          found += Site(application, Right(described(kind, symbol)))
        )
    }

    private def effects(application: tpd.Apply, symbol: Symbol, receiver: Option[tpd.Tree]): Option[Kind] = {
      val unseen  = Calls.receiver(receiver, allocated) == Receiver.Fresh
      val dropped = application.tpe.widen.isRef(defn.UnitClass)
      Axioms.effects(axioms.of(symbol, receiver)).view.filterNot(effect => unseen && silent(effect)).map(_.kind)
        .find(kind => Eager(kind) || dropped && Dropped(kind))
    }

    // Acting on a value the method allocated is invisible to its callers, whatever the call does besides.
    private def silent(effect: Effect[Nothing]): Boolean = effect.onThis || effect.kind == Kind.Unknown

    private def described(kind: Kind, symbol: Symbol): String = {
      val name = symbol.name.show
      if (kind != Kind.Random) s"calls $name" else if (name == "randomUUID") "draws a UUID" else s"draws $name"
    }
  }
}
