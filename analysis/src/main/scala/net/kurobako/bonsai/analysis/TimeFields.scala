package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.ConstantType
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object TimeFields {

  private val Durations =
    Seq("scala.concurrent.duration.Duration", "java.time.Duration", "java.util.concurrent.TimeUnit")

  private val Conversions = Map(
    "toNanos"   -> "nanoseconds",
    "toMicros"  -> "microseconds",
    "toMillis"  -> "milliseconds",
    "toSeconds" -> "seconds",
    "toMinutes" -> "minutes",
    "toHours"   -> "hours",
    "toDays"    -> "days"
  )

  private val Epochs = Map("toEpochMilli" -> "milliseconds", "getEpochSecond" -> "seconds")

  private val Counted = Map(
    "NANOS"   -> "nanoseconds",
    "MICROS"  -> "microseconds",
    "MILLIS"  -> "milliseconds",
    "SECONDS" -> "seconds",
    "MINUTES" -> "minutes",
    "HOURS"   -> "hours",
    "DAYS"    -> "days"
  )

  // a field that names its unit, or an epoch, is meant to be read as one
  private val Named = Set(
    "nanos",
    "micros",
    "millis",
    "ms",
    "secs",
    "seconds",
    "minutes",
    "hours",
    "days",
    "nano",
    "micro",
    "milli",
    "second",
    "epoch"
  )

  private val Depth = 3

  // operations whose result keeps the unit of their operands
  private val Additive = Set("+", "-", "unary_-", "min", "max", "abs", "toLong", "toInt", "toDouble")
  private val Kept     = Additive ++ Set("*", "/", "%")

  private val Suffixes = Map(
    "Nanos"   -> "nanoseconds",
    "Millis"  -> "milliseconds",
    "Seconds" -> "seconds",
    "Minutes" -> "minutes",
    "Hours"   -> "hours",
    "Days"    -> "days"
  )

  private val Postfixes = Seq(
    "nanoseconds"  -> Seq("nanoseconds", "nanos", "nanosecond", "nano"),
    "microseconds" -> Seq("microseconds", "micros", "microsecond", "micro"),
    "milliseconds" -> Seq("milliseconds", "millis", "millisecond", "milli"),
    "seconds"      -> Seq("seconds", "second"),
    "minutes"      -> Seq("minutes", "minute"),
    "hours"        -> Seq("hours", "hour"),
    "days"         -> Seq("days", "day")
  ).flatMap((unit, names) => names.map(_ -> unit)).toMap

  private def branches(tree: tpd.Tree): Option[List[tpd.Tree]] = tree match {
    case tpd.If(_, positive, negative) => Some(List(positive, negative))
    case tpd.Match(_, cases)           => Some(cases.map(_.body))
    case tpd.Block(_, expression)      => Some(List(expression))
    case tpd.Inlined(_, _, expansion)  => Some(List(expansion))
    case _                             => None
  }

  private def declared(field: String): Boolean =
    field.split("(?<=[a-z0-9])(?=[A-Z])|_").exists(word => Named(word.toLowerCase))
}

// The time unit each argument of a construction of a case class or of a call of the build gives to a `Long` parameter,
// where the argument is built from one unit conversion of a duration, an instant, or the system clock through
// arithmetic, branches, and local values, and the unit each method reads its `Long` parameters in.
private class TimeFields(symbols: Symbols, callSites: CallSites, lines: Lines) {
  import TimeFields.*
  import symbols.*

  private val stores   = mutable.ArrayBuffer.empty[TimeUnits.Store]
  private val defined  = mutable.ArrayBuffer.empty[TimeUnits.Parameter]
  private val readings = mutable.ArrayBuffer.empty[TimeUnits.Reading]
  private val passes   = mutable.ArrayBuffer.empty[TimeUnits.Pass]

  def model: TimeUnits.Model =
    TimeUnits.Model(stores.toVector, defined.toVector, readings.toVector, passes.toVector)

  def define(method: tpd.DefDef)(using Context): Unit = {
    val symbol     = method.symbol
    val parameters = method.termParamss.flatten.map(_.symbol).zipWithIndex.filter((parameter, _) => counts(parameter))
    if (parameters.nonEmpty && !symbol.isConstructor && !symbol.is(Flags.Synthetic))
      key(symbol).foreach { node =>
        val returned = sources(method.rhs, Depth)
        parameters.foreach { (parameter, index) =>
          defined += TimeUnits.Parameter(
            slot(symbol, index),
            node,
            s"${Finding.short(qualifiedName(symbol))}(${parameter.name})",
            returned(parameter)
          )
        }
      }
  }

  def observe(tree: tpd.Tree, owner: Option[String], method: Option[Symbol])(using Context): Unit = tree match {
    case application: tpd.Apply =>
      constructed(application)
      converting(application)
      owner.foreach(node => called(application, node, Finding.short(method.fold(node)(qualifiedName(_)))))
    case select: tpd.Select
        if Calls.qualified(Calls.owner(select.symbol)) == "scala.concurrent.duration.DurationConversions" =>
      Postfixes.get(select.name.toString).foreach(reads(select.qualifier, _))
    case _ => ()
  }

  private def counts(parameter: Symbol)(using Context): Boolean = parameter.info.widenExpr.isRef(defn.LongClass)

  private def slot(method: Symbol, index: Int)(using Context): Dictionaries.Slot =
    Dictionaries.Slot(callSites.calleeKey(method), index)

  private def slots(argument: tpd.Tree)(using Context): Vector[Dictionaries.Slot] =
    sources(argument, Depth).toVector.flatMap { parameter =>
      val method = parameter.owner
      Option.when(method.is(Flags.Method) && !method.isConstructor && !method.isAnonymousFunction)(method)
        .flatMap(method =>
          Calls.termClauses(method).flatten.zipWithIndex.collectFirst {
            case (declared, index) if declared.name == parameter.name => slot(method, index)
          }
        )
    }

  private def constructed(application: tpd.Apply)(using Context): Unit = {
    val cls   = callSites.constructs(application.symbol)
    val first = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (cls.exists && cls.is(Flags.CaseClass) && first.exists(_ eq application)) {
      val parameters = Calls.constructorParameters(cls).toVector
      if (parameters.sizeIs == application.args.size)
        key(cls).foreach { node =>
          parameters.zip(application.args).foreach { (parameter, argument) =>
            val field = parameter.name.toString
            if (counts(parameter) && !callSites.omitted(argument)) {
              slots(argument).foreach(readings += TimeUnits.Reading.Stores(_, qualifiedName(cls), field))
              unit(argument).foreach(found =>
                stores += TimeUnits.Store(
                  qualifiedName(cls),
                  node,
                  cls.enclosingPackageClass.fullName.toString,
                  field,
                  found,
                  !rescaled(argument, Depth),
                  declared(field),
                  suppressions(cls)
                )
              )
            }
          }
        }
    }
  }

  private def called(application: tpd.Apply, node: String, caller: String)(using Context): Unit = {
    val method = application.symbol
    if (method.is(Flags.Method) && !method.isConstructor && output(method).isDefined) {
      val parameters = Calls.termClauses(method).flatten
      val arguments  = Calls.arguments(application)
      if (parameters.sizeIs == arguments.size && !callSites.constructs(method).exists)
        parameters.zip(arguments).zipWithIndex.foreach { case ((parameter, argument), index) =>
          if (counts(parameter) && !callSites.omitted(argument)) {
            val into                                           = slot(method, index)
            def pass(count: Either[Dictionaries.Slot, String]) =
              passes += TimeUnits.Pass(into, count, caller, node, lines.line(argument.sourcePos))
            unit(argument).filterNot(_ => rescaled(argument, Depth)) match {
              case Some(found) => pass(Right(found)): Unit
              case None        =>
                slots(argument).foreach { from =>
                  readings += TimeUnits.Reading.Forwards(from, into)
                  pass(Left(from))
                }
            }
          }
        }
    }
  }

  private def converting(application: tpd.Apply)(using Context): Unit = {
    val method    = application.symbol
    val name      = method.name.toString
    val arguments = application.args
    def receiver  = Calls.selected(application.fun).flatMap(select => constant(select.qualifier))
    def chosen(count: tpd.Tree, unit: Option[String]): Unit =
      unit.fold(slots(count).foreach(readings += TimeUnits.Reading.Chooses(_)))(reads(count, _))
    Calls.qualified(Calls.owner(method)) match {
      case "java.time.Instant" if name == "ofEpochMilli"  => arguments.foreach(reads(_, "milliseconds"))
      case "java.time.Instant" if name == "ofEpochSecond" =>
        arguments.zip(Seq("seconds", "nanoseconds")).foreach(reads)
      case "java.time.Duration" if name == "ofSeconds" => arguments.zip(Seq("seconds", "nanoseconds")).foreach(reads)
      case "java.time.Instant" | "java.time.Duration"  => (name, arguments) match {
          case ("of" | "plus" | "minus", List(count, unit)) => chosen(count, constant(unit))
          case (_, List(count)) if Seq("of", "plus", "minus").exists(name.startsWith(_)) =>
            Suffixes.get(name.stripPrefix("of").stripPrefix("plus").stripPrefix("minus")).foreach(reads(count, _))
          case _ => ()
        }
      case "scala.concurrent.duration.Duration" | "scala.concurrent.duration.FiniteDuration" =>
        (name, arguments) match {
          case ("apply" | "<init>", List(count, unit)) => chosen(count, constant(unit))
          case ("fromNanos", List(count))              => reads(count, "nanoseconds")
          case _                                       => ()
        }
      case "java.util.concurrent.TimeUnit" => (name, arguments) match {
          case ("convert", List(count, unit))                                   => chosen(count, constant(unit))
          case (_, count :: _) if name == "sleep" || Conversions.contains(name) => chosen(count, receiver)
          case _                                                                => ()
        }
      case "java.lang.Thread" if name == "sleep" => arguments.zip(Seq("milliseconds", "nanoseconds")).foreach(reads)
      case _                                     => ()
    }
  }

  private def reads(count: tpd.Tree, unit: String)(using Context): Unit =
    slots(count).foreach(readings += TimeUnits.Reading.Converts(_, unit))

  private def constant(tree: tpd.Tree)(using Context): Option[String] = {
    val value = callSites.origin(Calls.unconverted(tree))
    val name  = value match {
      case tpd.Select(_, name) => name.toString
      case tpd.Ident(name)     => name.toString
      case _                   => ""
    }
    if (Classes.derives(value.tpe.widenDealias, "java.time.temporal.ChronoUnit")) Counted.get(name)
    else if (Classes.derives(value.tpe.widenDealias, "java.util.concurrent.TimeUnit"))
      Some(name.toLowerCase).filter(Conversions.values.toSet)
    else None
  }

  private def sources(tree: tpd.Tree, depth: Int)(using Context): Set[Symbol] = Calls.unconverted(tree) match {
    case ident @ tpd.Ident(_) =>
      val origin = callSites.origin(ident)
      if (ident.symbol.is(Flags.Param)) Set(ident.symbol)
      else if (depth > 0 && (origin ne ident)) sources(origin, depth - 1)
      else Set.empty
    case tpd.Select(qualifier, name) if Additive(name.toString)                    => sources(qualifier, depth)
    case tpd.Apply(function, arguments) if Additive(function.symbol.name.toString) =>
      (Calls.selected(function).map(_.qualifier).toList ++ arguments).flatMap(sources(_, depth)).toSet
    case other => branches(other).fold(Set.empty[Symbol])(_.flatMap(sources(_, depth)).toSet)
  }

  private def unit(argument: tpd.Tree)(using Context): Option[String] = {
    val found = units(argument, Depth)
    Option.when(found.sizeIs == 1)(found.head)
  }

  private def units(tree: tpd.Tree, depth: Int)(using Context): Set[String] = Calls.unconverted(tree) match {
    case ident @ tpd.Ident(_) =>
      val origin = callSites.origin(ident)
      if (depth > 0 && (origin ne ident)) units(origin, depth - 1) else Set.empty
    case select @ tpd.Select(qualifier, name) =>
      converted(select).fold(if (Kept(name.toString)) units(qualifier, depth) else Set.empty)(Set(_))
    case tpd.Apply(function, arguments) =>
      val receiver = function match {
        case select @ tpd.Select(qualifier, _) => converted(select).toRight(List(qualifier))
        case _                                 => Left(Nil)
      }
      receiver.fold(
        operands =>
          if (Kept(function.symbol.name.toString)) (operands ++ arguments).flatMap(units(_, depth)).toSet
          else Set.empty,
        Set(_)
      )
    case other => branches(other).fold(Set.empty[String])(_.flatMap(units(_, depth)).toSet)
  }

  private def rescaled(tree: tpd.Tree, depth: Int)(using Context): Boolean = Calls.unconverted(tree) match {
    case ident @ tpd.Ident(_) =>
      val origin = callSites.origin(ident)
      depth > 0 && (origin ne ident) && rescaled(origin, depth - 1)
    case select @ tpd.Select(qualifier, _) => converted(select).isEmpty && rescaled(qualifier, depth)
    case tpd.Apply(function, arguments)    =>
      val operands = Calls.selected(function).filter(converted(_).isEmpty).map(_.qualifier).toList
      val name     = function.symbol.name.toString
      def constant = (operands ++ arguments).exists(_.tpe.widenTermRefExpr match {
        case ConstantType(_) => true
        case _               => false
      })
      def counted(trees: List[tpd.Tree]) = trees.exists(units(_, depth).nonEmpty)
      name == "/" && (constant || counted(arguments)) ||
      name == "*" && (constant || counted(operands) && counted(arguments)) ||
      Kept(name) && (operands ++ arguments).exists(rescaled(_, depth))
    case other => branches(other).exists(_.exists(rescaled(_, depth)))
  }

  private def converted(select: tpd.Select)(using Context): Option[String] = {
    val name     = select.name.toString
    val receiver = select.qualifier
    if (Classes.derives(receiver.tpe.widenDealias, Durations*) && Conversions.contains(name)) Conversions.get(name)
    else if (Classes.derives(receiver.tpe.widenDealias, "java.time.Instant")) Epochs.get(name)
    else if (name == "currentTimeMillis" && select.symbol.owner.fullName.toString == "java.lang.System")
      Some("milliseconds")
    else if (name == "between" && Classes.derives(receiver.tpe.widenDealias, "java.time.temporal.ChronoUnit"))
      receiver match {
        case tpd.Select(_, unit) => Counted.get(unit.toString)
        case _                   => None
      }
    else None
  }
}
