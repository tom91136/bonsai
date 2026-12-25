package net.kurobako.bonsai.plugin

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.transform.TypeTestsCasts
import dotty.tools.dotc.util.Spans.Span
import java.lang.invoke.MethodHandles

// Whether a pattern match could test a value of `from` for `to` at run time, by the compiler's own rule for unchecked
// type tests. A patch release may add a flag to its method (3.3.6 and 3.6.4 do), so it is called by name, which links
// on every patch release of the line the plugin was built for.
private object Checkability {
  private val method = TypeTestsCasts.getClass.getMethods.filter(_.getName == "whyUncheckable").head
  private val flags  = method.getParameterTypes.toVector.filter(_ == classOf[Boolean]).map(_ => Boolean.box(false))
  private val test   = MethodHandles.publicLookup().unreflect(method).bindTo(TypeTestsCasts)

  def testable(from: Type, to: Type, span: Span)(using context: Context): Boolean =
    test.invokeWithArguments((Vector[Object](from, to, Long.box(span.coords)) ++ flags :+ context)*) == ""
}
