package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

/** Public signatures that hide meaning in position or in the absence of a type: `Any` and `AnyRef`, tuples, and runs of
  * three or more parameters of the same primitive or `String` type, unless they are axes in conventional order. A tuple
  * counts when it is the whole type of a parameter or result, or a type argument of `Option`, a standard sequence, or
  * an effect type, at any depth through those, such as `IO[Option[(Name, Int)]]`. Tuples under other type constructors,
  * such as function types, `Map`, or `Ordering[(A, B)]`, and named tuples, are left alone. Abstract declarations count
  * as definitions do. Local definitions, and members of private ones, are not public.
  */
class PublicSignatures extends SemanticRule("PublicSignatures") {
  private val untyped    = Set("scala/Any#", "scala/AnyRef#", "java/lang/Object#")
  private val primitives = Set(
    "scala/Int#",
    "scala/Long#",
    "scala/Double#",
    "scala/Float#",
    "scala/Short#",
    "scala/Byte#",
    "scala/Boolean#",
    "scala/Char#",
    "scala/Predef.String#",
    "java/lang/String#"
  )
  private val containers = Set(
    "scala/Option#",
    "scala/Array#",
    "scala/package.List#",
    "scala/package.Vector#",
    "scala/package.Seq#",
    "scala/package.IndexedSeq#",
    "scala/package.Iterator#",
    "scala/package.LazyList#",
    "scala/Predef.Set#",
    "scala/collection/immutable/List#",
    "scala/collection/immutable/Vector#",
    "scala/collection/Seq#",
    "scala/collection/immutable/Seq#",
    "scala/collection/IndexedSeq#",
    "scala/collection/immutable/IndexedSeq#",
    "scala/collection/Iterator#",
    "scala/collection/immutable/LazyList#",
    "scala/collection/Set#",
    "scala/collection/immutable/Set#"
  )
  private val effects = Set("cats/effect/IO#", "cats/effect/SyncIO#", "zio/ZIO#", "monix/eval/Task#")
  private val axes    = List("x", "y", "z", "w")

  override def fix(using document: SemanticDocument): Patch = document.tree.collect {
    case method: Defn.Def => checked(method, method.mods, method.paramClauseGroups, method.decltpe)
    case method: Decl.Def => checked(method, method.mods, method.paramClauseGroups, Some(method.decltpe))
  }.asPatch

  private def checked(method: Tree, mods: List[Mod], groups: List[Member.ParamClauseGroup], result: Option[Type])(using
      SemanticDocument
  ): Patch =
    if (!definitions.public(mods) || !ancestry.reachable(method, mods) || definitions.has[Mod.Override](mods))
      Patch.empty
    else {
      val parameters = definitions.explicit(groups)
      val types      = parameters.flatMap(_.decltpe) ++ result
      val any        = types.collect {
        case tpe if untyped(definitions.symbol(tpe).value) =>
          lint("any-type", "Any in a public signature gives up type checking at every call", tpe.pos)
      }
      val tuples = types.flatMap(unnamedTuples(_)).map(tuple =>
        lint("tuple-type", "a tuple in a public signature names its parts by position", tuple.pos)
      )
      val runs = parameters.map(parameter =>
        parameter.decltpe.filter(_ => parameter.default.isEmpty).map(definitions.symbol(_).value).filter(primitives)
      )
        .zip(parameters).sliding(3).collectFirst {
          case Seq((Some(first), leading), (Some(second), middle), (Some(third), last))
              if first == second && second == third &&
                !axes.containsSlice(List(leading, middle, last).map(_.name.value)) =>
            lint(
              "primitive-run",
              s"three or more ${first.split('/').last.stripSuffix("#")} parameters in a row " +
                s"(${leading.name.value}, ${middle.name.value}, ${last.name.value}, line ${last.pos.startLine + 1}) " +
                "are easy to swap",
              last.pos
            )
        }
      (any ++ tuples ++ runs).asPatch
    }

  private def unnamedTuples(tpe: Type)(using SemanticDocument): List[Type.Tuple] = tpe match {
    case tuple: Type.Tuple if !tuple.args.exists(_.isInstanceOf[Type.TypedParam]) => List(tuple)
    case application: Type.Apply if reporting(application) => application.argClause.values.flatMap(unnamedTuples(_))
    case _                                                 => Nil
  }

  private def reporting(application: Type.Apply)(using SemanticDocument): Boolean = {
    val constructor = definitions.dealias(definitions.symbol(application))
    containers(constructor.value) || effects(constructor.value) || definitions.abstracted(constructor)
  }
}
