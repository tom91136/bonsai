package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Types.ConstantType
import dotty.tools.dotc.core.Types.HKTypeLambda
import dotty.tools.dotc.core.Types.SkolemType
import dotty.tools.dotc.core.Types.TermRef
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeBounds
import dotty.tools.dotc.core.Types.TypeRef

private object PublicTypes {
  val Checks: Set[Check] = Set(Check.MissingPublicType)
}

/** Public members that leave their type to inference, unless the inferred type cannot be written in source (such as a
  * skolem path-dependent type) or is a compile-time constant whose explicit annotation would widen it.
  */
private class PublicTypes(checks: Checks)(using Context) {
  def run(tree: tpd.Tree): Unit = Walker().traverse(tree)

  private class Walker extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = {
      tree match {
        case definition: tpd.DefDef => checkDef(definition)
        case definition: tpd.ValDef => checkVal(definition)
        case _                      => ()
      }
      traverseChildren(tree)
    }
  }

  private def checkDef(definition: tpd.DefDef): Unit = {
    val symbol = definition.symbol
    if (
      !symbol.isConstructor && !symbol.isAnonymousFunction &&
      !symbol.name.is(DefaultGetterName) && !symbol.is(Flags.Transparent) &&
      !symbol.isOneOf(
        Flags.Synthetic | Flags.Accessor | Flags.Artifact | Flags.Given | Flags.Case | Flags.Enum | Flags.Macro |
          Flags.Exported
      ) &&
      !wrapping(symbol) && missing(definition, symbol)
    ) report(definition)
  }

  // the conversion the compiler writes for an implicit class has nowhere to state its type
  private def wrapping(symbol: Symbol): Boolean = symbol.is(Flags.Implicit) && {
    val wrapper = symbol.info.finalResultType.classSymbol
    wrapper.is(Flags.Implicit) && wrapper.name.toTermName == symbol.name
  }

  private def checkVal(definition: tpd.ValDef): Unit = {
    val symbol = definition.symbol
    if (
      !wildcard(symbol) &&
      !symbol.isOneOf(
        Flags.Synthetic | Flags.Accessor | Flags.Artifact | Flags.Module | Flags.Given | Flags.Case | Flags.Enum |
          Flags.Param | Flags.ParamAccessor
      ) &&
      !constant(definition, symbol) && missing(definition, symbol)
    ) report(definition)
  }

  private def missing(definition: tpd.ValOrDefDef, symbol: Symbol): Boolean =
    Trees.real(definition) && inferred(definition.tpt) && !definition.rhs.isEmpty && publicReachable(symbol) &&
      !unwriteable(definition.tpt.tpe, symbol)

  private def report(definition: tpd.ValOrDefDef): Unit =
    checks(Check.MissingPublicType, "a public member names its type", definition.namePos)

  private def wildcard(symbol: Symbol): Boolean =
    symbol.name == nme.WILDCARD || symbol.name.toString.startsWith("_$")

  private def inferred(tpt: tpd.Tree): Boolean =
    !tpt.span.exists || tpt.span.isSynthetic || tpt.span.isZeroExtent

  private def constant(definition: tpd.ValDef, symbol: Symbol): Boolean =
    (symbol.is(Flags.Final) || symbol.is(Flags.Inline)) &&
      definition.tpt.tpe.widenTermRefExpr.isInstanceOf[ConstantType]

  private def publicReachable(symbol: Symbol): Boolean =
    symbol.exists && symbol.owner.isClass && !symbol.owner.is(Flags.Package) && public(symbol) &&
      enclosingReachable(symbol.owner)

  private def public(symbol: Symbol): Boolean =
    !symbol.isOneOf(Flags.Private | Flags.Protected | Flags.Local) && !symbol.privateWithin.exists

  @annotation.tailrec
  private def enclosingReachable(owner: Symbol): Boolean =
    if (!owner.exists || owner.is(Flags.Package)) true
    else if (!owner.isClass || owner.isAnonymousClass || !public(owner)) false
    else enclosingReachable(owner.owner)

  private def unwriteable(tpe: Type, definition: Symbol): Boolean = tpe.existsPart {
    case _: SkolemType      => true
    case bounds: TypeBounds =>
      bounds.lo.isInstanceOf[HKTypeLambda] || bounds.hi.isInstanceOf[HKTypeLambda]
    case ref: TermRef => ref.symbol.exists && ref.symbol.owner.isTerm && ref.symbol.owner != definition
    case ref: TypeRef => ref.symbol.exists && ref.symbol.owner.isTerm && !ref.symbol.is(Flags.TypeParam)
    case _            => false
  }
}
