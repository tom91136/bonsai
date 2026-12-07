package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

private object MutableExposure {
  private object mutables {
    private val MutableJava =
      Set("java/util/ArrayList#", "java/util/HashMap#", "java/util/HashSet#", "java/util/LinkedList#")

    def contains(symbol: Symbol): Boolean =
      symbol.value.startsWith("scala/collection/mutable/") || symbol.value == "scala/Array#" ||
        MutableJava(symbol.value) || MutableLibraries(symbol.value)

    // ujson's values hold mutable maps and buffers.
    private val MutableLibraries = Set("ujson/Value#", "ujson/Obj#", "ujson/Arr#")
  }
}

/** Mutable state reachable from outside its owner: mutable collections held by `object`s, which are global, and public
  * members exposing mutable collections or arrays. Members of a class nothing outside can reach, because it or an
  * enclosing definition is private or local, are not exposed.
  */
class MutableExposure extends SemanticRule("MutableExposure") {
  override def fix(using document: SemanticDocument): Patch = document.tree.collect {
    case owner: Defn.Object => definitions.members(owner.templ).collect {
        case value: Defn.Val if definitions.public(value.mods) && mutable(value.decltpe, value.pats) =>
          lint(
            "global-state",
            s"${owner.name.value} holds a mutable collection, which is global mutable state",
            value.pos
          )
      }.asPatch
    case owner: Defn.Class if ancestry.reachable(owner, owner.mods) =>
      exposedParams(owner) + exposed(definitions.members(owner.templ))
    case owner: Defn.Trait if ancestry.reachable(owner, owner.mods) =>
      exposed(definitions.members(owner.templ))
  }.asPatch

  private def exposedParams(owner: Defn.Class)(using SemanticDocument): Patch = {
    val isCase = definitions.has[Mod.Case](owner.mods)
    owner.ctor.paramClauses.zipWithIndex.flatMap { case (clause, index) =>
      clause.values.collect {
        case param
            if definitions.public(param.mods) &&
              ((isCase && index == 0) || definitions.has[Mod.ValParam](param.mods) ||
                definitions.has[Mod.VarParam](param.mods)) &&
              param.decltpe.exists(tpe => MutableExposure.mutables.contains(definitions.symbol(tpe))) =>
          lint(
            "exposed-mutable",
            if (isCase) "this case class field holds a mutable collection; use an immutable collection"
            else "this public value exposes a mutable collection; expose a read-only view",
            param.pos
          )
      }
    }.asPatch
  }

  private def exposed(stats: List[Stat])(using SemanticDocument): Patch = {
    val fields = stats.flatMap {
      case value: Defn.Val    => value.pats.collect { case Pat.Var(name) => name.value }
      case variable: Defn.Var => variable.pats.collect { case Pat.Var(name) => name.value }
      case _                  => Nil
    }.toSet
    stats.collect {
      case value: Defn.Val if definitions.public(value.mods) && mutable(value.decltpe, value.pats) =>
        lint("exposed-mutable", "this public value exposes a mutable collection; expose a read-only view", value.pos)
      case method: Defn.Def
          if definitions.public(method.mods) &&
            method.decltpe.exists(tpe => MutableExposure.mutables.contains(definitions.symbol(tpe))) &&
            returnsField(method.body, fields) =>
        lint(
          "exposed-mutable",
          "this public method returns a mutable collection; return a read-only view",
          method.name.pos
        )
    }.asPatch
  }

  private def returnsField(body: Term, fields: Set[String]): Boolean = body match {
    case Term.Name(name)                 => fields(name)
    case Term.Select(_, Term.Name(name)) => fields(name)
    case Term.Block(stats)               => stats.lastOption.exists {
        case term: Term => returnsField(term, fields)
        case _          => false
      }
    case _ => false
  }

  // Inferred types are read from the definition's own symbol, which SemanticDB records within the same file.
  private def mutable(declared: Option[Type], patterns: List[Pat])(using SemanticDocument): Boolean =
    declared.map(tpe => MutableExposure.mutables.contains(definitions.symbol(tpe))).getOrElse(patterns.exists {
      case Pat.Var(name) => definitions.info(name.symbol).exists(_.signature match {
          case ValueSignature(TypeRef(_, symbol, _)) => MutableExposure.mutables.contains(symbol)
          case _                                     => false
        })
      case _ => false
    })
}
