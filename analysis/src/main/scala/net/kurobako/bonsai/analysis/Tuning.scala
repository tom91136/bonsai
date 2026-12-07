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

  def fixed(symbol: Symbol)(using Context): Boolean =
    symbol.isTerm && symbol.owner.is(Flags.ModuleClass) &&
      !symbol.isOneOf(Flags.Method | Flags.Mutable) && !symbol.allOverriddenSymbols.hasNext

  /** Whether `symbol` is a public number or duration held by a `val` of an object that overrides nothing, which is the
    * value a method of the object may take as a parameter.
    */
  def constant(symbol: Symbol)(using Context): Boolean =
    fixed(symbol) && !symbol.isOneOf(Flags.Private | Flags.Protected) && !symbol.privateWithin.exists &&
      measure(symbol.info)
}
