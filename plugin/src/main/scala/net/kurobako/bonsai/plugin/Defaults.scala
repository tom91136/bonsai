package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import net.kurobako.bonsai.effects.*
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Defaults {
  val Checks: Set[Check] = Set(Check.ImpureDefault)
}

/** Reports constructor parameter defaults that read the clock or environment, or construct a stateful object or
  * non-case build class, hiding a collaborator that callers should supply explicitly.
  */
private class Defaults(checks: Checks)(using Context) {
  private val EnvMethods    = Set("getenv", "getProperty", "getProperties")
  private val SysEnv        = Set("env", "props")
  private val LibraryPrefix = Vector(
    "scala.",
    "java.",
    "javax.",
    "dotty.",
    "cats.",
    "zio.",
    "munit.",
    "org.scalatest.",
    "ujson.",
    "upickle."
  )

  def run(tree: tpd.Tree): Unit = Walker().traverse(tree)

  private class Walker extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = {
      tree match {
        case definition: tpd.DefDef if !definition.rhs.isEmpty =>
          definition.symbol.name match {
            case DefaultGetterName(nme.CONSTRUCTOR, index) => inspect(definition, index)
            case _                                         => ()
          }
        case _ => ()
      }
      traverseChildren(tree)
    }
  }

  private def inspect(definition: tpd.DefDef, index: Int): Unit = {
    val cls = definition.symbol.owner.companionClass
    if (cls.exists && cls.isClass && !cls.is(Flags.Synthetic)) {
      val parameter = Calls.termClauses(cls.primaryConstructor).flatten
        .lift(index).map(_.name.toString).getOrElse(s"parameter $index")
      offender(definition.rhs).foreach { (site, reason) =>
        checks(
          Check.ImpureDefault,
          s"default for ${cls.name}.$parameter $reason; require the argument instead",
          if (Trees.real(site)) site.srcPos else definition.srcPos
        )
      }
    }
  }

  private def offender(tree: tpd.Tree): Option[(tpd.Tree, String)] = {
    val finder = Finder()
    finder.traverse(tree)
    finder.found.headOption
  }

  private class Finder extends tpd.TreeTraverser {
    val found: mutable.ListBuffer[(tpd.Tree, String)] = mutable.ListBuffer.empty

    override def traverse(tree: tpd.Tree)(using Context): Unit =
      if (found.nonEmpty) ()
      else
        tree match {
          case _: (tpd.DefDef | tpd.TypeDef)        => ()
          case _ if Calls.lambda(tree).isDefined    => ()
          case application @ tpd.Apply(function, _) =>
            reason(application, function.symbol) match {
              case Some(hit) => found += hit
              case None      => traverseChildren(application)
            }
          case select: tpd.Select =>
            reason(select, select.symbol) match {
              case Some(hit) => found += hit
              case None      => traverseChildren(select)
            }
          case _ => traverseChildren(tree)
        }
  }

  private def reason(site: tpd.Tree, symbol: Symbol): Option[(tpd.Tree, String)] =
    if (!symbol.exists) None
    else if (symbol.isConstructor) {
      val target = symbol.owner
      Option.when(collaborator(target))((site, s"constructs ${target.name}"))
    } else {
      val owner   = Calls.qualified(symbol.owner)
      val name    = symbol.name.toString
      val full    = s"$owner.$name"
      val display =
        if (owner == "scala.sys.package" || owner == "scala.sys") s"sys.$name"
        else s"${symbol.owner.name.toString.stripSuffix("$")}.$name"
      if (clock(owner, name, full)) Some((site, s"reads the clock ($display)"))
      else if (environment(owner, name)) Some((site, s"reads the environment ($display)"))
      else None
    }

  private def clock(owner: String, name: String, full: String): Boolean =
    Axioms.Clocks(full) ||
      owner.startsWith("java.time.") && name == "now" ||
      owner == "java.time.Clock" && name.startsWith("system") ||
      full == "scala.concurrent.duration.Deadline.now"

  private def environment(owner: String, name: String): Boolean =
    owner == "java.lang.System" && EnvMethods(name) ||
      (owner == "scala.sys.package" || owner == "scala.sys") && SysEnv(name)

  private def collaborator(target: Symbol): Boolean =
    target.exists && target.isClass && !target.is(Flags.Module) && !target.is(Flags.Trait) &&
      !target.is(Flags.Abstract) && !target.isAnonymousClass && !target.derivesFrom(defn.ThrowableClass) &&
      (Purity.stateful(target.typeRef) ||
        !target.is(Flags.Case) && !target.isDerivedValueClass &&
        (target.isDefinedInCurrentRun || !LibraryPrefix.exists(Calls.qualified(target).startsWith(_))))
}
