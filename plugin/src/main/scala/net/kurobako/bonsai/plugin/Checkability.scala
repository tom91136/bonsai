package net.kurobako.bonsai.plugin

import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.transform.TypeTestsCasts
import dotty.tools.dotc.util.Spans.Span

// Whether a pattern match could test a value of `from` for `to` at run time, by the compiler's own rule for unchecked
// type tests. Its method takes a further flag in every line but 3.4 and 3.5, so the call is chosen by its type.
private object Checkability {
  object Arity {
    given three: Arity[(Type, Type, Span) => String] = (test, from, to, span) => test(from, to, span)

    given four: Arity[(Type, Type, Span, Boolean) => String] = (test, from, to, span) => test(from, to, span, false)
  }

  trait Arity[F] {
    def unchecked(test: F, from: Type, to: Type, span: Span): String
  }

  private def ask[F](test: F, from: Type, to: Type, span: Span)(using arity: Arity[F]): String =
    arity.unchecked(test, from, to, span)

  def testable(from: Type, to: Type, span: Span)(using Context): Boolean =
    ask(TypeTestsCasts.whyUncheckable, from, to, span).isEmpty
}
