package net.kurobako.bonsai.analysis

import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameOps.isOperatorName
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Symbols.requiredClass
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeBounds
import dotty.tools.dotc.core.Types.TypeRef
import scala.annotation.tailrec
import scala.collection.mutable

private class OrphanGivenObserver(symbols: Symbols) {
  private val instances = mutable.ArrayBuffer.empty[OrphanGivens.Instance]

  def model: Vector[OrphanGivens.Instance] = instances.toVector

  def observe(unit: CompilationUnit)(using Context): Unit =
    symbols.located(unit).foreach((output, file) => Walk(output, file).traverse(unit.tpdTree))

  private def holder(symbol: Symbol)(using Context): Option[Option[Symbol]] = {
    val owner = symbol.owner
    if (symbol.isOneOf(Flags.Private | Flags.Protected) || symbol.privateWithin.exists) None
    else if (owner.is(Flags.Package) || owner.isTopLevelDefinitionsObject) Some(None)
    else Option.when(owner.is(Flags.ModuleClass) && !owner.isPackageObject)(Some(owner))
  }

  private def declared(definition: tpd.MemberDef)(using Context): Option[(Type, List[Symbol])] = {
    val symbol = definition.symbol
    definition match {
      case tpd.TypeDef(_, template: tpd.Template)
          if symbol.is(Flags.Given) || symbol.is(Flags.ModuleClass) && symbol.sourceModule.is(Flags.Given) =>
        template.parents.collectFirst {
          case parent if parent.tpe.classSymbol != defn.ObjectClass => parent.tpe -> symbol.typeParams
        }
      case value: tpd.ValDef if symbol.is(Flags.Given) && !symbol.isOneOf(Flags.Module | Flags.Param) =>
        Some(value.tpt.tpe -> Nil)
      case method: tpd.DefDef if symbol.is(Flags.Given) && !forwards(method) =>
        Some(method.tpt.tpe -> method.leadingTypeParams.map(_.symbol))
      case _ => None
    }
  }

  // `given ... with` parameters declares its class and a method of the same name, which creates it.
  private def forwards(method: tpd.DefDef)(using Context): Boolean = {
    val created = method.tpt.tpe.classSymbol
    created.owner == method.symbol.owner && created.name.toTermName == method.symbol.name.toTermName
  }

  @tailrec
  private def named(tpe: Type)(using Context): Option[Symbol] = tpe match {
    case applied: AppliedType => named(applied.tycon)
    case reference: TypeRef   => Option.when(reference.symbol.exists)(reference.symbol)
    case _                    => None
  }

  private def companion(symbol: Symbol)(using Context): Symbol =
    if (symbol.isClass) symbol.companionModule.moduleClass
    else symbol.owner.info.decl(symbol.name.toTermName).suchThat(_.is(Flags.Module)).symbol.moduleClass

  private def bound(parameter: Symbol)(using Context): Option[Symbol] = parameter.info match {
    case TypeBounds(_, high) => named(high)
    case _                   => None
  }

  private def instanced(constructor: Symbol)(using Context): Boolean =
    !defn.isFunctionSymbol(constructor) && !defn.isTupleClass(constructor) &&
      !constructor.name.toTermName.isOperatorName &&
      constructor != requiredClass("scala.Conversion")

  private def origin(constructor: Symbol)(using Context): OrphanGivens.TypeClass = {
    val holding = if (constructor.isClass) constructor else constructor.owner
    symbols.output(holding).fold(OrphanGivens.TypeClass.Library(Keys.binary(holding).replace('.', '/')))(output =>
      OrphanGivens.TypeClass.Built(output.module)
    )
  }

  private def home(symbol: Symbol)(using Context): Option[OrphanGivens.Home] =
    if (!symbol.isClass && !symbol.is(Flags.Opaque)) None
    else symbols.output(symbol).map(output => OrphanGivens.Home(output.module, output.scope))

  private class Walk(output: Output, file: String) extends tpd.TreeTraverser {

    override def traverse(tree: tpd.Tree)(using Context): Unit = {
      tree match {
        case definition: tpd.MemberDef if definition.symbol.exists => judge(definition)
        case _                                                     => ()
      }
      traverseChildren(tree)
    }

    private def judge(definition: tpd.MemberDef)(using Context): Unit =
      for {
        owner                   <- holder(definition.symbol)
        (applied, parameters)   <- declared(definition)
        (constructor, argument) <- applied match {
          case AppliedType(tycon, arguments) => named(tycon).map(_ -> arguments.flatMap(named(_)))
          case _                             => None
        }
        if instanced(constructor)
        types = (argument ++ argument.filter(parameters.toSet).flatMap(bound(_))).toVector
        if !(constructor +: types).exists(found => owner.contains(companion(found)))
        declared <- symbols.declaration(
          definition.symbol,
          Finding.short(symbols.qualifiedName(definition.symbol)),
          file
        )
      } instances += OrphanGivens.Instance(declared, output.module, origin(constructor), types.flatMap(home(_)))
  }
}
