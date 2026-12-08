package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.ThisType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeMap
import dotty.tools.dotc.core.Types.TypeRef
import net.kurobako.bonsai.lifting.*

private object IdentityMembers {
  val Checks: Set[Check] = Set(Check.IdentityMember)
}

private class IdentityMembers(checks: Checks)(using Context) {

  def run(tree: tpd.Tree): Unit = tree.foreachSubTree {
    case method: tpd.DefDef => member(method)
    case _                  => ()
  }

  private def member(method: tpd.DefDef): Unit =
    if (candidate(method))
      referenced(method).foreach((reference, named) =>
        if (reportable(reference.tpe.widen, method.tpt.tpe))
          checks(
            Check.IdentityMember,
            s"${method.symbol.name} returns $named unchanged; use the value itself and remove the member",
            method.srcPos
          )
      )

  private def candidate(method: tpd.DefDef): Boolean = {
    val symbol = method.symbol
    val owner  = symbol.owner
    symbol.exists && symbol.is(Flags.Method) && !method.rhs.isEmpty &&
    !symbol.isOneOf(Flags.Synthetic | Flags.Deferred | Flags.Inline | Flags.Override) &&
    !symbol.isConstructor && !symbol.allOverriddenSymbols.hasNext && !symbol.name.is(DefaultGetterName) &&
    symbol.isEffectivelyFinal &&
    owner.isClass && !owner.isAnonymousClass && !owner.is(Flags.Given) && !owner.sourceModule.is(Flags.Given) &&
    !method.termParamss.exists(_.exists(parameter => parameter.symbol.isOneOf(Flags.GivenOrImplicit))) &&
    !method.tpt.tpe.isInstanceOf[ThisType]
  }

  private def referenced(method: tpd.DefDef): Option[(tpd.Tree, String)] =
    Calls.peelInlined(method.rhs) match {
      case tree @ tpd.This(_) => Some((tree, "its receiver"))
      case tree: tpd.Ident    =>
        val symbol = tree.symbol
        method.termParamss.flatten.find(_.symbol == symbol) match {
          case Some(parameter) =>
            val receiver = method.symbol.is(Flags.ExtensionMethod) &&
              method.termParamss.head.headOption.contains(parameter)
            Some((tree, if (receiver) "its receiver" else s"its parameter ${parameter.name}"))
          case None => None
        }
      case _ => None
    }

  // wrapping a value in an opaque type is a conversion, as revealing one without a bound is
  private def reportable(returned: Type, result: Type): Boolean = {
    val seenReturned = outside(returned)
    val seenResult   = outside(result)
    seenReturned <:< seenResult && (seenResult =:= result || seenReturned =:= seenResult)
  }

  private class Outside(seen: Set[Symbol])(using Context) extends TypeMap {
    def apply(tpe: Type): Type = tpe match {
      case AppliedType(constructor: TypeRef, arguments)
          if constructor.symbol.isOpaqueAlias && !seen(constructor.symbol) =>
        Outside(seen + constructor.symbol)(constructor.symbol.info.hiBound.appliedTo(arguments))
      case reference: TypeRef if reference.symbol.isOpaqueAlias && !seen(reference.symbol) =>
        Outside(seen + reference.symbol)(reference.symbol.info.hiBound)
      case _ => mapOver(tpe)
    }
  }

  private def outside(tpe: Type): Type = Outside(Set.empty)(tpe)
}
