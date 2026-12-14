package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Mode
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeMap
import dotty.tools.dotc.core.Types.TypeRef
import dotty.tools.dotc.typer.Implicits
import dotty.tools.dotc.util.SrcPos
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object SpecialisedTwins {
  val Checks: Set[Check] = Set(Check.SpecialisedTwin)
}

private class SpecialisedTwins(checks: Checks)(using Context) {

  def run(tree: tpd.Tree): Unit = {
    val owners = mutable.Map.empty[Symbol, mutable.ListBuffer[tpd.DefDef]]
    tree.foreachSubTree {
      case method: tpd.DefDef if candidate(method) =>
        owners.getOrElseUpdate(method.symbol.owner, mutable.ListBuffer.empty) += method
      case _ => ()
    }
    owners.values.foreach(pairs)
  }

  private def candidate(method: tpd.DefDef): Boolean = {
    val symbol = method.symbol
    symbol.exists && symbol.is(Flags.Method) && !method.rhs.isEmpty && !symbol.is(Flags.Synthetic) &&
    !symbol.isConstructor && symbol.owner.isClass
  }

  private def pairs(methods: mutable.ListBuffer[tpd.DefDef]): Unit = {
    val reported = mutable.Set.empty[Symbol]
    val groups   = methods.groupBy(method => explicit(method).map(_.size))
    methods.foreach { twin =>
      groups.getOrElse(explicit(twin).map(_.size), Nil).foreach { general =>
        if (
          !reported(twin.symbol) && general.symbol != twin.symbol &&
          general.leadingTypeParams.size > twin.leadingTypeParams.size
        )
          specialised(general, twin).foreach { (general, fixed) =>
            reported += twin.symbol
            checks(Check.SpecialisedTwin, message(general, twin, fixed), twin.srcPos)
          }
      }
    }
  }

  private def specialised(general: tpd.DefDef, twin: tpd.DefDef): Option[(tpd.DefDef, List[(Symbol, Type)])] = {
    val matching      = Matching(general.leadingTypeParams.map(_.symbol), twin.leadingTypeParams.map(_.symbol))
    val generalValues = explicit(general)
    val twinValues    = explicit(twin)
    val shape         = generalValues.map(_.size) == twinValues.map(_.size)
    val parameters    =
      generalValues.flatten.zip(twinValues.flatten).forall((left, right) => matching(left.tpt.tpe, right.tpt.tpe))
    val result   = matching(general.tpt.tpe, twin.tpt.tpe)
    val evidence = Option.when(shape && parameters && result && matching.complete && !trivial(twin))(()).flatMap(_ =>
      passed(general, twin, Fixed(matching.fixed))
    )
    if (!evidence.exists(sameBody(general, twin, Fixed(matching.fixed), _))) None
    else
      Some(
        (
          general,
          general.leadingTypeParams
            .map(_.symbol)
            .filter(matching.fixedParameters)
            .flatMap(parameter => matching.fixed.get(parameter).map(parameter -> _))
        )
      )
  }

  private def trivial(method: tpd.DefDef): Boolean = Calls.peelInlined(method.rhs) match {
    case _: tpd.Literal                                                                => true
    case tree: tpd.Ident if method.termParamss.flatten.exists(_.symbol == tree.symbol) => true
    case tree => tree.tpe.widen.isRef(defn.NothingClass)
  }

  private def explicit(method: tpd.DefDef): List[List[tpd.ValDef]] =
    method.termParamss.filterNot(contextual)

  private def contextual(clause: List[tpd.ValDef]): Boolean =
    clause.nonEmpty && clause.forall(_.symbol.isOneOf(Flags.GivenOrImplicit))

  // what each contextual parameter of the general method receives in a call from the twin: a contextual parameter of
  // the twin, or the given the compiler finds where the twin is declared
  private def passed(general: tpd.DefDef, twin: tpd.DefDef, fixed: Fixed): Option[Map[Symbol, Symbol]] = {
    val own = twin.termParamss.filter(contextual).flatten
    general.termParamss.filter(contextual).flatten.foldLeft(Option(Map.empty[Symbol, Symbol])) { (found, parameter) =>
      val tpe = fixed(parameter.tpt.tpe)
      found.flatMap(known =>
        own.find(_.tpt.tpe =:= tpe).map(_.symbol).orElse(summoned(tpe, twin.srcPos)).map(to =>
          known.updated(parameter.symbol, to)
        )
      )
    }
  }

  private def summoned(tpe: Type, position: SrcPos)(using context: Context): Option[Symbol] =
    try {
      given Context = context.withPhase(context.base.typerPhase).addMode(Mode.NoInline)
      val argument  = context.typer.inferImplicitArg(tpe, position.span)
      Option.unless(argument.isEmpty || argument.tpe.isInstanceOf[Implicits.SearchFailureType])(argument.symbol)
    } catch case _: Throwable => None

  private def sameBody(general: tpd.DefDef, twin: tpd.DefDef, fixed: Fixed, evidence: Map[Symbol, Symbol]): Boolean = {
    val sameness = Branches.Sameness(fixed(_), evidence)
    explicit(general).flatten.zip(explicit(twin).flatten).foreach((left, right) =>
      val _ = sameness.rename(left.symbol, right.symbol)
    )
    sameness(general.rhs, twin.rhs)
  }

  private def message(general: tpd.DefDef, twin: tpd.DefDef, fixed: List[(Symbol, Type)]): String = {
    val types = fixed.map((parameter, tpe) => s"${parameter.name} fixed to ${tpe.show}").mkString(", ")
    s"${twin.symbol.name} has the body of ${general.symbol.name} with $types; call ${general.symbol.name} instead"
  }

  private class Matching(generalParameters: List[Symbol], twinParameters: List[Symbol])(using Context) {
    private val general = generalParameters.toSet
    private val twin    = twinParameters.toSet
    private val bound   = mutable.Map.empty[Symbol, Type]

    def apply(generalType: Type, twinType: Type): Boolean =
      matchType(generalType.dealiasKeepOpaques, twinType.dealiasKeepOpaques)

    private def matchType(generalType: Type, twinType: Type): Boolean = generalType match {
      case reference: TypeRef if general(reference.symbol) => bind(reference.symbol, twinType)
      case AppliedType(constructor, arguments)             =>
        twinType match {
          case AppliedType(twinConstructor, twinArguments) if arguments.size == twinArguments.size =>
            matchType(constructor, twinConstructor) &&
            arguments.lazyZip(twinArguments).forall((left, right) => matchType(left, right))
          case _ => plain(generalType, twinType)
        }
      case _ => plain(generalType, twinType)
    }

    private def plain(generalType: Type, twinType: Type): Boolean =
      !generalType.existsPart {
        case reference: TypeRef => general(reference.symbol)
        case _                  => false
      } && generalType =:= twinType

    private def bind(parameter: Symbol, twinType: Type): Boolean = bound.get(parameter) match {
      case Some(previous) => previous =:= twinType
      case None           =>
        bound(parameter) = twinType
        true
    }

    def fixed: Map[Symbol, Type] = bound.toMap

    def fixedParameters: Set[Symbol] =
      bound.collect { case (parameter, tpe) if !twin(tpe.typeSymbol) => parameter }.toSet

    def complete: Boolean = {
      val targets = bound.values.collect {
        case reference: TypeRef if twin(reference.symbol) => reference.symbol
      }.toList
      bound.size == generalParameters.size && targets.size == twinParameters.size &&
      targets.toSet == twinParameters.toSet
    }
  }

  private class Fixed(bindings: Map[Symbol, Type])(using Context) extends TypeMap {
    def apply(tpe: Type): Type = tpe match {
      case reference: TypeRef if bindings.contains(reference.symbol) => apply(bindings(reference.symbol))
      case _                                                         => mapOver(tpe)
    }
  }
}
