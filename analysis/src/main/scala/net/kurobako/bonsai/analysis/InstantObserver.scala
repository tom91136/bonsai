package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object InstantObserver {

  private val Depth = 3

  private val Comparing =
    Set("isBefore", "isAfter", "compareTo", "equals", "==", "!=", "<", "<=", ">", ">=", "min", "max") ++
      Set("lt", "gt", "lteq", "gteq", "compare", "equiv")

  private val Shifts = Set("plusSeconds", "plusMillis", "minusSeconds", "minusMillis")

  private val Wrapping = Set("apply", "pure", "delay", "blocking", "successful", "succeed")

  private val Mapping = Set("map", "flatMap")

  private val Coarse = Set("MILLIS", "SECONDS", "MINUTES", "HOURS", "HALF_DAYS", "DAYS")

  private val Fine = Set("NANOS", "MICROS")
}

// Where the instants of the build come from: a clock, a truncation, a field of a case class, or a method result, read
// through local values and the functions that an effect or a container is mapped with.
private class InstantObserver(symbols: Symbols, callSites: CallSites, dispatching: Dispatch, lines: Lines) {
  import InstantObserver.*
  import symbols.*

  private val fields      = mutable.ArrayBuffer.empty[Instants.Keyed[Instants.Origin.Field]]
  private val results     = mutable.ArrayBuffer.empty[Instants.Keyed[String]]
  private val passes      = mutable.ArrayBuffer.empty[Instants.Keyed[Dictionaries.Slot]]
  private val methods     = mutable.ArrayBuffer.empty[Symbol]
  private val concluded   = mutable.ArrayBuffer.empty[Instants.Method]
  private val invoked     = mutable.Set.empty[String]
  private val comparisons = mutable.ArrayBuffer.empty[Instants.Comparison]
  private val bound       = mutable.Map.empty[Symbol, Set[Instants.Origin]]

  // the overrides of a method are known once every class of the build is
  def conclude()(using Context): Unit = concluded ++= methods.map(declared(_))

  def model: Instants.Model = Instants.Model(
    fields.toVector,
    results.toVector,
    passes.toVector,
    concluded.toVector,
    invoked.toSet,
    comparisons.toVector
  )

  private def declared(method: Symbol)(using Context): Instants.Method = {
    val takes = Calls.termClauses(method).flatten.exists(parameter => carries(parameter.info.widenExpr))
    val bases =
      if (takes && method.owner.isClass) (method.allOverriddenSymbols ++ dispatching.overridden(method)).toVector
      else Vector.empty
    Instants.Method(callSites.calleeKey(method), Keys.of(method), bases.map(callSites.calleeKey(_)))
  }

  def define(symbol: Symbol, body: tpd.Tree)(using Context): Unit = {
    if (symbol.is(Flags.Method) && !symbol.isConstructor && !symbol.isAnonymousFunction) methods += symbol
    if (
      !body.isEmpty && !symbol.is(Flags.Synthetic) && !symbol.isConstructor &&
      (symbol.is(Flags.Method) || symbol.owner.isClass) && carries(symbol.info.finalResultType)
    ) results += Instants.Keyed(callSites.calleeKey(symbol), origins(body, Depth))
  }

  private def called(application: tpd.Apply)(using Context): Unit = {
    val method = application.symbol
    if (method.is(Flags.Method) && !method.isConstructor && output(method).isDefined) {
      val parameters = Calls.termClauses(method).flatten
      val arguments  = Calls.arguments(application)
      if (parameters.sizeIs == arguments.size) {
        val key = callSites.calleeKey(method)
        invoked += key
        parameters.zip(arguments).zipWithIndex.foreach { case ((parameter, argument), index) =>
          if (carries(parameter.info.widenExpr))
            passes += Instants.Keyed(Dictionaries.Slot(key, index), origins(argument, Depth))
        }
      }
    }
  }

  def observe(tree: tpd.Tree, owner: Option[String], method: Option[Symbol])(using Context): Unit = tree match {
    case application: tpd.Apply =>
      constructed(application)
      mapped(application)
      called(application)
      owner.foreach(node => compared(application, node, Finding.short(method.fold(node)(qualifiedName(_)))))
    case _ => ()
  }

  private def instant(tpe: Type)(using Context): Boolean =
    tpe.widen.dealias.classSymbol == Classes.required("java.time.Instant")

  private def carries(tpe: Type)(using Context): Boolean = instant(tpe) ||
    (tpe.widen.dealias match {
      case AppliedType(_, arguments) => arguments.lastOption.exists(carries(_))
      case _                         => false
    })

  private def constructed(application: tpd.Apply)(using Context): Unit = {
    val cls   = callSites.constructs(application.symbol)
    val first = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (cls.exists && cls.is(Flags.CaseClass) && first.exists(_ eq application)) {
      val parameters = Calls.constructorParameters(cls)
      if (parameters.sizeIs == application.args.size)
        parameters.zip(application.args).foreach { (parameter, argument) =>
          // a copy keeps the field it leaves out, while a construction takes the default
          if (
            carries(parameter.info.widenExpr) && !(callSites.omitted(argument) && application.symbol.name == nme.copy)
          )
            fields += Instants.Keyed(
              Instants.Origin.Field(qualifiedName(cls), parameter.name.toString),
              if (callSites.omitted(argument)) Set(Instants.Origin.Unknown) else origins(argument, Depth)
            )
        }
    }
  }

  private def mapped(application: tpd.Apply)(using Context): Unit =
    for {
      select    <- Calls.selected(application.fun) if carries(select.qualifier.tpe)
      argument  <- application.args
      function  <- Calls.lambda(argument)
      parameter <- function.termParamss.flatten match {
        case List(only) if instant(only.tpt.tpe) => Some(only.symbol)
        case _                                   => None
      }
    } bound(parameter) = origins(select.qualifier, Depth)

  private def compared(application: tpd.Apply, node: String, caller: String)(using Context): Unit = {
    val operator = application.symbol.name.toString
    if (Comparing(operator)) {
      val receiver = Calls.selected(application.fun).map(select => unordered(select.qualifier))
      (receiver.toList ++ Calls.arguments(application)).filter(operand => instant(operand.tpe)) match {
        case List(left, right) =>
          val sides = (origins(left, Depth), origins(right, Depth))
          if (sides._1 != Set(Instants.Origin.Unknown) && sides._2 != Set(Instants.Origin.Unknown))
            comparisons += Instants.Comparison(
              sides._1,
              sides._2,
              operator,
              caller,
              node,
              lines.line(application.sourcePos)
            )
        case _ => ()
      }
    }
  }

  // `a < b` converts `a` to the operations of its ordering
  private def unordered(tree: tpd.Tree)(using Context): tpd.Tree = {
    val Calls.Spine(function, nodes) = Calls.spine(Calls.peel(tree))
    nodes.collectFirst { case clause: tpd.Apply => clause.args } match {
      case Some(List(converted)) if function.symbol.is(Flags.Implicit) => converted
      case _                                                           => tree
    }
  }

  private def origins(tree: tpd.Tree, depth: Int)(using Context): Set[Instants.Origin] = {
    val bare = Calls.unconverted(tree)
    if (bare.tpe.isRef(defn.NothingClass)) Set.empty
    else
      bare match {
        case reference: (tpd.Ident | tpd.Select) => referred(reference, depth)
        case application: tpd.Apply              => applied(application, depth)
        case tpd.TypeApply(function, _)          => origins(function, depth)
        case tpd.Try(block, cases, _)            => (block :: cases.map(_.body)).flatMap(origins(_, depth)).toSet
        case other                               =>
          TimeFields.branches(other).fold(Set(Instants.Origin.Unknown))(_.flatMap(origins(_, depth)).toSet)
      }
  }

  private def clock(symbol: Symbol)(using Context): Boolean =
    symbol.name.toString == "realTimeInstant" && Calls.qualified(Calls.owner(symbol)).startsWith("cats.effect.")

  private def referred(reference: tpd.Tree, depth: Int)(using Context): Set[Instants.Origin] = {
    val symbol = reference.symbol
    val origin = callSites.origin(reference)
    if (bound.contains(symbol)) bound(symbol)
    else if (symbol == defn.NoneModule) Set.empty
    else if (clock(symbol)) Set(Instants.Origin.Clock)
    else if (symbol.is(Flags.ParamAccessor) && symbol.owner.is(Flags.CaseClass) && !symbol.owner.is(Flags.ModuleClass))
      Set(Instants.Origin.Field(qualifiedName(symbol.owner), symbol.name.toString))
    else if (symbol.is(Flags.Param))
      Set(TimeFields.slotOf(symbol, callSites).fold(Instants.Origin.Unknown)(Instants.Origin.Parameter(_)))
    else if ((origin ne reference) && depth > 0) origins(origin, depth - 1)
    else if ((symbol.is(Flags.Method) || symbol.owner.isClass) && output(symbol).isDefined)
      Set(Instants.Origin.Result(callSites.calleeKey(symbol)))
    else Set(Instants.Origin.Unknown)
  }

  private def applied(application: tpd.Apply, depth: Int)(using Context): Set[Instants.Origin] = {
    val method    = application.symbol
    val name      = method.name.toString
    val arguments = application.args
    val receiver  = Calls.selected(application.fun).map(_.qualifier)
    def received  = receiver.fold(Set(Instants.Origin.Unknown))(origins(_, depth))
    Calls.qualified(Calls.owner(method)) match {
      case "java.time.Instant" if name == "now"                                    => Set(Instants.Origin.Clock)
      case "java.time.Clock" if name == "instant"                                  => Set(Instants.Origin.Clock)
      case "java.time.Instant" if name == "ofEpochMilli"                           => Set(Instants.Origin.Truncated)
      case "java.time.Instant" if name == "ofEpochSecond" && arguments.sizeIs == 1 => Set(Instants.Origin.Truncated)
      case "java.time.Instant" if name == "truncatedTo"                            =>
        arguments.map(callSites.origin(_)) match {
          case List(tpd.Select(_, unit)) if Coarse(unit.toString) => Set(Instants.Origin.Truncated)
          case List(tpd.Select(_, unit)) if Fine(unit.toString)   => received
          case _                                                  => Set(Instants.Origin.Unknown)
        }
      case "java.time.Instant" if Shifts(name)                                   => received
      case _ if clock(method)                                                    => Set(Instants.Origin.Clock)
      case _ if carries(method.info.finalResultType) && output(method).isDefined =>
        Set(Instants.Origin.Result(callSites.calleeKey(method)))
      case _ if Mapping(name) =>
        arguments.flatMap(Calls.lambda(_)) match {
          case List(function) => origins(function.rhs, depth)
          case _              => Set(Instants.Origin.Unknown)
        }
      // a function value applied is no factory of what it is given
      case _
          if Wrapping(name) && arguments.sizeIs == 1 && carries(application.tpe) &&
            (name != "apply" || receiver.exists(_.symbol.is(Flags.Module))) =>
        origins(arguments.head, depth)
      case _ => Set(Instants.Origin.Unknown)
    }
  }
}
