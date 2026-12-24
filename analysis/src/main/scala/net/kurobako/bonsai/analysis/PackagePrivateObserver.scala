package net.kurobako.bonsai.analysis

import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameOps.getterName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Types.NamedType
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable

private class PackagePrivateObserver(symbols: Symbols) {
  private val declarations = mutable.ArrayBuffer.empty[PackagePrivate.Declaration]
  private val references   = mutable.Set.empty[PackagePrivate.Reference]

  private val Qualified = raw"\bprivate\s*\[".r

  def model: PackagePrivate.Model = PackagePrivate.Model(declarations.toVector, references.toSet)

  def observe(unit: CompilationUnit)(using Context): Unit =
    first(unit.tpdTree).foreach(symbol =>
      symbols.output(symbol).foreach(output => Walk(output, symbols.sourcePath(symbol)).traverse(unit.tpdTree))
    )

  private def first(tree: tpd.Tree)(using Context): Option[Symbol] = tree match {
    case tpd.PackageDef(_, statements) => statements.view.flatMap(first(_)).headOption
    case definition: tpd.MemberDef     => Some(definition.symbol)
    case _                             => None
  }

  // The compiler records a plain `private` of a top-level definition as private to its package, so only the source
  // tells it from the written qualifier.
  private def qualified(definition: tpd.MemberDef)(using Context): Boolean = {
    val owner = definition.symbol.owner.skipWeakOwner
    !owner.is(Flags.Package) || definition.symbol.privateWithin != owner ||
    Qualified.findFirstIn(
      String(definition.source.content().slice(definition.span.start, definition.span.point))
    ).isDefined
  }

  private def restricted(symbol: Symbol)(using Context): Boolean =
    symbol.exists && !symbol.isOneOf(Flags.Private | Flags.Protected) && symbol.privateWithin.exists &&
      symbol.privateWithin.is(Flags.Package)

  @tailrec
  private def declared(symbol: Symbol)(using Context): Symbol =
    if (!symbol.exists) symbol
    else if (symbol.is(Flags.Module) && symbol.isTerm) declared(symbol.moduleClass)
    else if (symbol.isSetter) symbol.owner.info.decl(symbol.name.asTermName.getterName).symbol
    else if (symbol.is(Flags.ModuleClass) && symbol.is(Flags.Synthetic) && symbol.companionClass.exists)
      symbol.companionClass
    else if (symbol.is(Flags.Synthetic) && (symbol.name == nme.apply || symbol.name == nme.copy)) {
      val cls = if (symbol.owner.is(Flags.ModuleClass)) symbol.owner.companionClass else symbol.owner
      if (cls.is(Flags.CaseClass)) cls.primaryConstructor else symbol
    } else symbol

  private def keyed(symbol: Symbol)(using Context): String =
    if (symbol.is(Flags.ModuleClass)) symbols.identified(symbol) + "$" else symbols.identified(symbol)

  private def shown(symbol: Symbol)(using Context): String =
    if (symbol.isConstructor) s"the constructor of ${Finding.simple(symbols.qualifiedName(symbol.owner))}"
    else Finding.short(symbols.qualifiedName(symbol))

  private class Walk(output: Output, file: String) extends tpd.TreeTraverser {

    override def traverse(tree: tpd.Tree)(using Context): Unit = {
      tree match {
        case definition: tpd.MemberDef if definition.symbol.exists =>
          declare(definition)
          definition.symbol.allOverriddenSymbols.foreach(refer(_))
          definition.symbol.annotations.foreach(annotation => traverse(annotation.tree))
        case unapply: tpd.UnApply   => matched(unapply)
        case inferred: tpd.TypeTree =>
          inferred.tpe.foreachPart {
            case named: NamedType => refer(named.symbol)
            case _                => ()
          }
        case _ => ()
      }
      if (!tree.isDef) refer(tree.symbol)
      traverseChildren(tree)
    }

    private def refer(symbol: Symbol)(using Context): Unit = {
      val target = declared(symbol)
      if (restricted(target))
        references += PackagePrivate.Reference(keyed(target), output.module, output.scope, file): Unit
    }

    // A pattern of a case class reads its fields without naming them.
    private def matched(unapply: tpd.UnApply)(using Context): Unit = {
      val cls = Calls.owner(unapply.fun.symbol).companionClass
      if (cls.is(Flags.CaseClass) && unapply.fun.symbol.is(Flags.Synthetic)) {
        val accessors = cls.info.decls.toList.filter(_.is(Flags.ParamAccessor)).groupBy(_.name)
        Calls.constructorParameters(cls).zip(unapply.patterns).foreach((field, pattern) =>
          if (!PatternShapes.ignored(pattern)) accessors.getOrElse(field.name, Nil).foreach(refer(_))
        )
      }
    }

    private def declare(definition: tpd.MemberDef)(using Context): Unit = {
      val symbol = definition.symbol
      if (
        restricted(symbol) && !symbol.isOneOf(Flags.Synthetic | Flags.Artifact | Flags.Exported) && !symbol.isSetter &&
        !(symbol.is(Flags.Module) && symbol.isTerm) && !(symbol.is(Flags.Param) && !symbol.is(Flags.ParamAccessor)) &&
        qualified(definition)
      ) symbols.key(symbol).foreach { node =>
        declarations += PackagePrivate.Declaration(
          keyed(symbol),
          node,
          shown(symbol),
          symbol.privateWithin.fullName.toString,
          output.module,
          file,
          symbols.lineOf(symbol),
          if (symbol.isClass || symbol.isType) Vector.empty
          else (Keys.of(symbol) ++ Option.when(symbol.is(Flags.Mutable))(symbol.setter).flatMap(Keys.of(_))).toVector,
          symbols.suppressions(symbol)
        ): Unit
      }
    }
  }
}
