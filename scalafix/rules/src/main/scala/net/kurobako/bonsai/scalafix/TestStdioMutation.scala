package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

/** Test sources that replace the streams of the whole process with `System.setOut`, `System.setErr`, or `System.setIn`,
  * which every suite running in the same JVM then shares. `Console.withOut` and its siblings are left alone, since they
  * rebind the stream for the calling thread only.
  */
class TestStdioMutation extends SemanticRule("TestStdioMutation") {
  private val Message =
    "replacing a System stream in a test changes it for every suite in the process; " +
      "pass the stream to the code under test instead"
  private val Targets = List("java/lang/System#setOut(", "java/lang/System#setErr(", "java/lang/System#setIn(")

  override def fix(using document: SemanticDocument): Patch =
    if (!definitions.testSource(document.input)) Patch.empty
    else
      document.tree.collect {
        case reference: Term.Ref if references.notSelectionName(reference) =>
          val symbol = reference.symbol.value
          Option.when(Targets.exists(symbol.startsWith(_)))(lint("test-stdio-mutation", Message, reference.pos))
      }.flatten.asPatch
}
