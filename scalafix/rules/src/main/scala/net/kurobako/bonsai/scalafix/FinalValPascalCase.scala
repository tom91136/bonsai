package net.kurobako.bonsai.scalafix

import scala.annotation.tailrec
import scala.meta.*
import scalafix.v1.*

/** Final values and constant object values use PascalCase, including acronym and numeric segments. */
class FinalValPascalCase extends SemanticRule("FinalValPascalCase") {
  private val Conventional =
    Set("empty", "none", "zero", "one", "unit", "default", "values", "sequential", "instance")
  private val Collections =
    Set("List", "Vector", "Seq", "Set", "Map", "IndexedSeq", "Array", "Option", "Some", "Left", "Right")
  private val ConstantSingletons = Set("Nil", "None")
  private val Operators          = Set("+", "-", "*", "/", "%", "++", "->", "|", "&", "^", "<<", ">>", ">>>")
  private val Unary              = Set("-", "+", "!", "~")
  private val DerivedMethods     =
    Set("toList", "toVector", "toSet", "toSeq", "toMap", "map", "filter", "distinct", "sorted")

  override def fix(using document: SemanticDocument): Patch = {
    val objectVals = document.tree.collect { case obj: Defn.Object =>
      obj.templ.body.stats.collect {
        case definition: Defn.Val
            if !definitions.has[Mod.Final](definition.mods) &&
              !definitions.has[Mod.Lazy](definition.mods) &&
              !definitions.has[Mod.Override](definition.mods) &&
              constantRhs(definition.rhs) =>
          definition.pats.flatMap(_.collect {
            case Pat.Var(name)
                if !Conventional(name.value) && !definitions.mayInherit(obj.templ, name.value) =>
              check(name)
          }).asPatch
      }.asPatch
    }.asPatch
    val explicitFinals = document.tree.collect {
      case definition: Defn.Val if definitions.has[Mod.Final](definition.mods) =>
        definition.pats.flatMap(_.collect { case Pat.Var(name) => check(name) }).asPatch
      case parameter: Term.Param
          if definitions.has[Mod.Final](parameter.mods) && definitions.has[Mod.ValParam](parameter.mods) =>
        check(parameter.name)
    }.asPatch
    objectVals + explicitFinals
  }

  private def check(name: Name): Patch =
    if (name.value.headOption.exists(_.isUpper) && name.value.forall(_.isLetterOrDigit)) Patch.empty
    else lint("final-val-name", "name final vals in PascalCase, for example MaximumBytes or HTTP2Port", name.pos)

  private def constantRhs(term: Term): Boolean = term match {
    case _: Lit                       => true
    case Term.Interpolate(_, _, args) => args.forall(constantRhs)
    case Term.Name(name)              => ConstantSingletons(name) || name.headOption.exists(_.isUpper)
    case Term.Select(qual, Term.Name("r" | "unanchored"))               => constantRhs(qual)
    case Term.Select(qual, Term.Name("values"))                         => staticRef(qual)
    case Term.Select(qual, Term.Name("empty"))                          => collectionRef(qual)
    case Term.Select(qual, Term.Name(method)) if DerivedMethods(method) => constantRhs(qual)
    case Term.Select(qual, Term.Name(name))               => name.headOption.exists(_.isUpper) && staticRef(qual)
    case Term.ApplyUnary(Term.Name(op), arg) if Unary(op) => constantRhs(arg)
    case Term.Tuple(args)                                 => args.forall(constantRhs)
    case Term.ApplyInfix.After_4_6_0(lhs, Term.Name(op), _, argClause) if Operators(op) =>
      constantRhs(lhs) && argClause.values.forall(constantRhs)
    case Term.Apply.After_4_6_0(Term.Select(qual, Term.Name(method)), _) if DerivedMethods(method) =>
      derivedFromValues(qual)
    case Term.Apply.After_4_6_0(fun, argClause) =>
      collectionRef(typeless(fun)) && argClause.values.forall(constantRhs)
    case Term.ApplyType.After_4_6_0(Term.Select(qual, Term.Name("empty")), _) => collectionRef(qual)
    case _                                                                    => false
  }

  @tailrec
  private def staticRef(term: Term): Boolean = term match {
    case _: Term.Name      => true
    case Term.Select(q, _) => staticRef(q)
    case _                 => false
  }

  @tailrec
  private def derivedFromValues(term: Term): Boolean = term match {
    case Term.Select(_, Term.Name("values"))                                             => true
    case Term.Select(qual, Term.Name(m)) if DerivedMethods(m)                            => derivedFromValues(qual)
    case Term.Apply.After_4_6_0(Term.Select(qual, Term.Name(m)), _) if DerivedMethods(m) =>
      derivedFromValues(qual)
    case _ => false
  }

  private def collectionRef(term: Term): Boolean = term match {
    case Term.Name(name)                    => Collections(name)
    case Term.Select(qual, Term.Name(name)) => Collections(name) && !qual.syntax.contains("mutable")
    case _                                  => false
  }

  private def typeless(term: Term): Term = term match {
    case Term.ApplyType.After_4_6_0(fun, _) => fun
    case _                                  => term
  }
}
