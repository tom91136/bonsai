package net.kurobako.bonsai.analysis

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*

private object Tuning {

  /** Whether `tpe` is a number or a duration, the types of the values a caller tunes a method with. */
  def measure(tpe: Type)(using Context): Boolean = {
    val widened = tpe.widen.dealias
    defn.ScalaNumericValueClasses().contains(widened.typeSymbol) ||
    Classes.derives(widened, "scala.concurrent.duration.Duration", "java.time.Duration")
  }

  /** Whether `symbol` is a public number or duration held by a `val` of an object that overrides nothing, which is the
    * value a method of the object may take as a parameter.
    */
  def constant(symbol: Symbol)(using Context): Boolean =
    symbol.isTerm && symbol.owner.is(Flags.ModuleClass) &&
      !symbol.isOneOf(Flags.Method | Flags.Mutable | Flags.Private) &&
      !symbol.is(Flags.Protected) && !symbol.privateWithin.exists && !symbol.allOverriddenSymbols.hasNext &&
      measure(symbol.info)
}
