package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

/** Flags process-global stdio mutation and `scala.Console` redirection in test sources. */
class TestStdioMutation extends SemanticRule("TestStdioMutation") {
  private val SystemMessage =
    "mutating process-global System stdio in tests races across suites; " +
      "pass streams explicitly or inject an output abstraction"
  private val ConsoleMessage =
    "redirecting scala.Console stdio in tests is unsafe under parallel or async execution; " +
      "pass streams explicitly or inject an output abstraction"
  private val Targets = List(
    "java/lang/System#setOut(" -> SystemMessage,
    "java/lang/System#setErr(" -> SystemMessage,
    "scala/Console.withOut("   -> ConsoleMessage,
    "scala/Console.withErr("   -> ConsoleMessage
  )

  override def fix(using document: SemanticDocument): Patch =
    if (!definitions.testSource(document.input)) Patch.empty
    else
      document.tree.collect {
        case reference: Term.Ref if references.notSelectionName(reference) =>
          val symbol = reference.symbol.value
          Targets.collectFirst {
            case (prefix, message) if symbol.startsWith(prefix) =>
              lint("test-stdio-mutation", message, reference.pos)
          }
      }.flatten.asPatch
}
