package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import net.kurobako.bonsai.effects.*
import net.kurobako.bonsai.lifting.{Purity as _, *}

/** Methods of a publicly constructible class that take nothing, throw on bad state, and return `this`. */
object Validators {

  // a check reads its instance, throws, and may call code whose effects are not known
  private val Checking = Set(Kind.Reads, Kind.Throws, Kind.Unknown)

  /** Whether `method` takes no parameters, returns its own class, checks with `require` or `throw` without writing or
    * copying, and returns `this` on every path that returns.
    */
  private[analysis] def identifying(method: Symbol, body: tpd.Tree)(using Context): Boolean = {
    val cls = method.owner
    cls.isClass && !cls.isOneOf(Flags.Abstract | Flags.Trait | Flags.ModuleClass | Flags.Private | Flags.Synthetic) &&
    !cls.isAnonymousClass && !cls.privateWithin.exists && constructible(cls) && method.typeParams.isEmpty &&
    Calls.termClauses(method).flatten.isEmpty &&
    method.info.finalResultType.widenDealias.typeSymbol == cls && {
      val results = leaves(body)
      results.exists(returnsThis(_, cls)) && results.forall(result => returnsThis(result, cls) || thrown(result))
    } && !body.existsSubTree(mutating(_)) && body.existsSubTree(checking(_))
  }

  private def constructible(cls: Symbol)(using Context): Boolean = {
    val constructor = cls.primaryConstructor
    constructor.exists && !constructor.isOneOf(Flags.Private | Flags.Protected) && !constructor.privateWithin.exists
  }

  private def leaves(tree: tpd.Tree)(using Context): Vector[tpd.Tree] = Calls.peel(tree) match {
    case tpd.If(_, thenp, elsep)  => leaves(thenp) ++ leaves(elsep)
    case tpd.Match(_, cases)      => cases.toVector.flatMap(found => leaves(found.body))
    case tpd.Block(_, expression) => leaves(expression)
    case other                    => Vector(other)
  }

  private def returnsThis(tree: tpd.Tree, cls: Symbol)(using Context): Boolean = tree match {
    case self: tpd.This => self.symbol == cls
    case _              => false
  }

  private def thrown(tree: tpd.Tree)(using Context): Boolean = tree match {
    case tpd.Apply(function, _) => function.symbol == defn.throwMethod
    case _                      => false
  }

  private def mutating(tree: tpd.Tree)(using Context): Boolean = tree match {
    case tpd.Assign(_, _) | tpd.Return(_, _) => true
    case tpd.Apply(function, _)              => function.symbol.name == nme.copy
    case _                                   => false
  }

  private def checking(tree: tpd.Tree)(using Context): Boolean = tree match {
    case tpd.Apply(function, _) =>
      function.symbol == defn.throwMethod ||
      function.symbol.name.toString == "require" && function.symbol.owner == defn.ScalaPredefModule.moduleClass
    case _ => false
  }

  def findings(designs: Designs.Model, purity: Purity.Model, nodes: Map[String, Node]): Vector[Finding] = {
    val effects = purity.methods.values.map(method => method.node -> method).toMap
    designs.methods.filter(method => method.identity && method.public).flatMap { method =>
      effects.get(method.node).filter(_.effects.forall(effect => Checking(effect.kind))).flatMap { known =>
        Finding.at(
          nodes,
          method.node,
          Finding.Rule.IdentityValidator,
          s"${Finding.short(method.name)} checks the instance and returns this, which adds nothing to the call; " +
            "return Unit, or a distinct type that only a checked value has",
          suppressed = known.suppressed,
          line = method.line
        )
      }
    }
  }
}
