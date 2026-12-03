package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

/** The enum cases the arguments of each construction of a case class refer to, where two of its parameters could be
  * named after cases.
  */
private[analysis] class CaseArguments(symbols: Symbols, callSites: CallSites) {
  import symbols.*

  private val constructions = mutable.ArrayBuffer.empty[CaseParameters.Construction]
  private val enumerations  = mutable.Map.empty[String, Vector[String]]

  def model: CaseParameters.Model = CaseParameters.Model(constructions.toVector, enumerations.toMap)

  def observe(application: tpd.Apply, owner: Option[String])(using Context): Unit = {
    val method = application.symbol
    val cls    = callSites.constructs(method)
    val first  = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (cls.exists && cls.is(Flags.CaseClass) && first.exists(_ eq application) && !exported(cls)) {
      val declared = Calls.termClauses(cls.primaryConstructor).headOption.getOrElse(Nil).toVector
      if (declared.sizeIs == application.args.size && camelled(declared)) {
        val parameters = declared.map(parameter =>
          CaseParameters.Parameter(parameter.name.toString, parameter.info.widenExpr.show)
        )
        if (parameters.map(_.shape).distinct.size < parameters.size)
          key(cls).foreach { node =>
            val arguments = application.args.toVector.map(argument =>
              if (!callSites.omitted(argument)) Some(referred(callSites.origin(argument)))
              else Option.unless(method.name == nme.copy)(Set.empty[CaseParameters.Case])
            )
            constructions += CaseParameters.Construction(
              qualifiedName(cls),
              node,
              parameters,
              arguments,
              owner.flatMap(nodes.get(_)).exists(_.test),
              suppressions(cls)
            )
          }
      }
    }
  }

  private def camelled(parameters: Vector[Symbol])(using Context): Boolean =
    parameters.count(_.name.toString.drop(1).exists(_.isUpper)) > 1

  private def referred(argument: tpd.Tree)(using Context): Set[CaseParameters.Case] =
    argument.filterSubTrees {
      case reference: (tpd.Ident | tpd.Select) => reference.symbol.isAllOf(Flags.EnumValue)
      case _                                   => false
    }.flatMap(reference => member(reference.symbol)).toSet

  private def member(value: Symbol)(using Context): Option[CaseParameters.Case] = {
    val enumeration = value.owner.companionClass
    Option.when(enumeration.exists && enumeration.is(Flags.Enum) && enumeration.children.forall(_.isTerm)) {
      val name = qualifiedName(enumeration)
      enumerations.getOrElseUpdate(name, enumeration.children.map(_.name.toString).toVector): Unit
      CaseParameters.Case(name, value.name.toString)
    }
  }
}
