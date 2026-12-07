package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

/** Flags unsafe URI and media-type parsing of compile-time constant strings in main sources. */
class UnsafeUriParsing extends SemanticRule("UnsafeUriParsing") {
  private val Targets = List(
    "org/http4s/Uri.unsafeFromString(" ->
      "parsing a constant string at runtime skips compile-time validation; use the uri\"...\" interpolator instead",
    "sttp/model/Uri.unsafeParse(" ->
      "parsing a constant string at runtime skips compile-time validation; use the uri\"...\" interpolator instead",
    "org/http4s/MediaType.unsafeParse(" ->
      "parsing a constant string at runtime skips compile-time validation; use the mediaType\"...\" interpolator or a MediaType constant instead"
  )

  override def fix(using document: SemanticDocument): Patch =
    if (definitions.testSource(document.input)) Patch.empty
    else {
      val constants = constantVals(document.tree)
      document.tree.collect {
        case call: Term.Apply if call.argClause.values.sizeIs == 1 =>
          val symbol = call.fun.symbol.value
          Targets.collectFirst { case (prefix, message) if symbol.startsWith(prefix) => message }
            .filter(_ => constantString(call.argClause.values.head, constants))
            .map(lint("unsafe-uri-parsing", _, call.pos))
      }.flatten.asPatch
    }

  private def constantVals(tree: Tree)(using SemanticDocument): Set[Symbol] = {
    val candidates = tree.collect {
      case definition: Defn.Val if nonOverridable(definition) =>
        definition.pats match {
          case List(Pat.Var(name)) => Some(name.symbol -> definition.rhs)
          case _                   => None
        }
    }.flatten
    @annotation.tailrec
    def fixpoint(known: Set[Symbol]): Set[Symbol] = {
      val next = candidates.collect { case (symbol, rhs) if constantString(rhs, known) => symbol }.toSet
      if (next == known) known else fixpoint(next)
    }
    fixpoint(Set.empty)
  }

  private def nonOverridable(definition: Defn.Val): Boolean =
    !definitions.has[Mod.Override](definition.mods) && (
      definitions.has[Mod.Final](definition.mods) ||
        definitions.has[Mod.Private](definition.mods) ||
        definition.parent.exists {
          case _: Term.Block       => true
          case body: Template.Body =>
            body.parent.flatMap(_.parent).exists {
              case _: Defn.Object  => true
              case cls: Defn.Class => definitions.has[Mod.Final](cls.mods)
              case _               => false
            }
          case _ => false
        }
    )

  private def constantString(term: Term, known: Set[Symbol])(using SemanticDocument): Boolean = term match {
    case _: Lit.String                                                                                  => true
    case Term.Interpolate(Term.Name("s" | "raw" | "f"), _, Nil)                                         => true
    case Term.ApplyInfix.After_4_6_0(lhs, Term.Name("+"), _, argClause) if argClause.values.sizeIs == 1 =>
      constantString(lhs, known) && constantString(argClause.values.head, known)
    case ref: (Term.Name | Term.Select) =>
      val symbol = ref.symbol
      known(symbol) || hasStringConstantType(symbol)
    case _ => false
  }

  private def hasStringConstantType(symbol: Symbol)(using SemanticDocument): Boolean =
    definitions.info(symbol).map(_.signature).exists {
      case ValueSignature(ConstantType(StringConstant(_)))          => true
      case MethodSignature(_, Nil, ConstantType(StringConstant(_))) => true
      case _                                                        => false
    }
}
