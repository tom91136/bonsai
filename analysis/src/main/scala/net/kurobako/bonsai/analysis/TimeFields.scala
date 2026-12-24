package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.defn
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
  private val Kept = Set("+", "-", "*", "/", "%", "unary_-", "min", "max", "abs", "toLong", "toInt", "toDouble")

  private def declared(field: String): Boolean =
    field.split("(?<=[a-z0-9])(?=[A-Z])|_").exists(word => Named(word.toLowerCase))
}

// The time unit each argument of a construction of a case class gives to a `Long` parameter, where the argument is
// built from one unit conversion of a duration, an instant, or the system clock through arithmetic, branches, and
// local values.
private[analysis] class TimeFields(symbols: Symbols, callSites: CallSites) {
  import TimeFields.*
  import symbols.*

  private val stores = mutable.ArrayBuffer.empty[TimeUnits.Store]

  def model: TimeUnits.Model = TimeUnits.Model(stores.toVector)

  def observe(application: tpd.Apply)(using Context): Unit = {
    val cls   = callSites.constructs(application.symbol)
    val first = Calls.spine(application).nodes.collectFirst { case clause: tpd.Apply => clause }
    if (cls.exists && cls.is(Flags.CaseClass) && first.exists(_ eq application)) {
      val parameters = Calls.constructorParameters(cls).toVector
      if (parameters.sizeIs == application.args.size)
        key(cls).foreach { node =>
          parameters.zip(application.args).foreach { (parameter, argument) =>
            val field = parameter.name.toString
            if (parameter.info.widenExpr.isRef(defn.LongClass) && !declared(field) && !callSites.omitted(argument))
              unit(argument, Depth).foreach(
                stores += TimeUnits.Store(
                  qualifiedName(cls),
                  node,
                  cls.enclosingPackageClass.fullName.toString,
                  field,
                  _,
                  suppressions(cls)
                )
              )
          }
        }
    }
  }

  private def unit(argument: tpd.Tree, depth: Int)(using Context): Option[String] = {
    val found = units(argument, depth)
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
    case tpd.If(_, positive, negative) => units(positive, depth) ++ units(negative, depth)
    case tpd.Match(_, cases)           => cases.flatMap(branch => units(branch.body, depth)).toSet
    case tpd.Block(_, expression)      => units(expression, depth)
    case tpd.Inlined(_, _, expansion)  => units(expansion, depth)
    case _                             => Set.empty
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
