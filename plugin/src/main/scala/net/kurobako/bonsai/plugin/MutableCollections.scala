package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.util.Spans.Span
import dotty.tools.dotc.util.SrcPos
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable

private object MutableCollections {
  val Checks: Set[Check] = Set(Check.MutableCollection)
}

// Reports written types that name a mutable collection, and expressions that create one, so a project either uses an
// immutable collection or suppresses the check where the mutation is needed. Concurrent collections have no immutable
// replacement and are left alone.
private class MutableCollections(checks: Checks)(using Context) {
  private val MutableIterable = Classes.required("scala.collection.mutable.Iterable")
  private val MutableString   = Classes.required("scala.collection.mutable.StringBuilder")
  private val JavaCollection  = Classes.required("java.util.Collection")
  private val JavaMap         = Classes.required("java.util.Map")

  def run(tree: tpd.Tree): Unit = Walker().traverse(tree)

  private class Walker extends tpd.TreeTraverser {
    private val suppressed = mutable.Set.empty[tpd.Tree]
    private val reported   = mutable.Set.empty[Span]

    override def traverse(tree: tpd.Tree)(using Context): Unit = walk(tree, spine = false)

    private def walk(tree: tpd.Tree, spine: Boolean)(using Context): Unit = tree match {
      case definition: tpd.DefDef if Trees.synthesised(definition) => ()
      case _ if tree.isType                                        => checkType(tree)
      case definition: tpd.ValDef                                  =>
        if (checkType(definition.tpt)) suppressed ++= rootCreation(definition.rhs)
        walk(definition.rhs, spine = false)
      case definition: tpd.DefDef =>
        if (checkType(definition.tpt)) suppressed ++= rootCreation(definition.rhs)
        definition.paramss.foreach(_.foreach(walk(_, spine = false)))
        walk(definition.rhs, spine = false)
      case definition: tpd.TypeDef =>
        walk(definition.rhs, spine = false)
      case allocation @ tpd.New(tpt) =>
        if (isMutable(tpt.tpe)) creation(allocation, None)
        else walk(tpt, spine = false)
      case application: tpd.Apply =>
        if (!spine) creation(application, receiver(application.fun))
        walk(application.fun, spine = true)
        application.args.foreach(walk(_, spine = false))
      case application: tpd.TypeApply =>
        if (!spine) creation(application, receiver(application.fun))
        walk(application.fun, spine = true)
        application.args.foreach(walk(_, spine = false))
      case selection: tpd.Select =>
        if (!spine && selection.symbol.is(Flags.Method) && !selection.symbol.is(Flags.Accessor))
          creation(selection, Some(selection.qualifier))
        walk(selection.qualifier, spine = false)
      case other => traverseChildren(other)
    }

    private def checkType(tree: tpd.Tree)(using Context): Boolean = {
      val before = reported.size
      if (written(tree) && isMutable(tree.tpe)) report(tree.tpe, tree.srcPos)
      else traverseChildren(tree)
      reported.size > before
    }

    private def creation(tree: tpd.Tree, receiver: Option[tpd.Tree])(using Context): Unit =
      if (
        !suppressed(tree) && Trees.real(tree) && !tree.symbol.is(Flags.Implicit) && isMutable(tree.tpe) &&
        !receiver.exists(target => isMutable(target.tpe)) && creates(tree)
      )
        report(tree.tpe, tree.srcPos)

    // Any other method hands out a collection someone else made: what constructs one is `new`, a method of the
    // companion of a mutable collection, or a conversion.
    private def creates(tree: tpd.Tree)(using Context): Boolean = tree match {
      case _: tpd.New => true
      case _          =>
        Calls.selected(Calls.spine(tree).function).exists(select =>
          converts(select.name.toString) || factory(select.qualifier.symbol)
        )
    }

    private def converts(name: String): Boolean =
      name == "clone" || name == "to" || name.startsWith("to") && name.lift(2).exists(_.isUpper)

    private def factory(module: Symbol)(using Context): Boolean =
      module.is(Flags.Module) && module.companionClass.exists && collection(module.companionClass.typeRef)

    private def collection(tpe: Type)(using Context): Boolean =
      tpe.derivesFrom(MutableIterable) || tpe.derivesFrom(JavaCollection) || tpe.derivesFrom(JavaMap)

    private def receiver(function: tpd.Tree): Option[tpd.Tree] =
      Calls.selected(function).map(_.qualifier)

    @tailrec
    private def rootCreation(tree: tpd.Tree)(using Context): Option[tpd.Tree] = {
      val peeled = Calls.peelInlined(tree)
      Calls.spine(peeled).function match {
        case select: tpd.Select if select.symbol.isConstructor =>
          Option.when(isMutable(select.qualifier.tpe))(select.qualifier)
        case _ =>
          peeled match {
            case application @ tpd.Apply(_, _)     => Option.when(isMutable(application.tpe))(application)
            case application @ tpd.TypeApply(_, _) => Option.when(isMutable(application.tpe))(application)
            case selection @ tpd.Select(_, _)
                if selection.symbol.is(Flags.Method) && !selection.symbol.is(Flags.Accessor) =>
              Option.when(isMutable(selection.tpe))(selection)
            case allocation @ tpd.New(_) => Option.when(isMutable(allocation.tpe))(allocation)
            case block: tpd.Block        => rootCreation(block.expr)
            case _                       => None
          }
      }
    }

    private def written(tree: tpd.Tree)(using Context): Boolean =
      Trees.real(tree) && !tree.span.isSynthetic && !tree.isInstanceOf[tpd.InferredTypeTree]

    private def isMutable(tpe: Type)(using Context): Boolean = {
      val widened      = tpe.widen.dealias
      val symbol       = widened.classSymbol
      val scalaMutable =
        widened.derivesFrom(MutableIterable) && !widened.derivesFrom(MutableString) &&
          !widened.derivesFrom(defn.ArrayClass)
      val javaMutable =
        symbol.exists && symbol.isClass && !symbol.is(Flags.Trait) && !symbol.is(Flags.Abstract) &&
          (widened.derivesFrom(JavaCollection) || widened.derivesFrom(JavaMap))
      (scalaMutable || javaMutable) && !Calls.qualified(symbol).startsWith("java.util.concurrent.")
    }

    private def name(tpe: Type)(using Context): String =
      Calls.qualified(tpe.widen.dealias.typeSymbol).stripPrefix("scala.collection.").stripPrefix("scala.")

    private def report(tpe: Type, position: SrcPos)(using Context): Unit =
      if (reported.add(position.span)) checks(
        Check.MutableCollection,
        s"${name(tpe)} is a mutable collection; use an immutable one, or suppress the check where the mutation is " +
          "needed",
        position
      )
  }
}
