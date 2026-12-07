/*
rule = TestStdioMutation
 */
package fix

import java.io.ByteArrayOutputStream
import java.io.PrintStream
import java.lang.System.setOut
import java.nio.charset.StandardCharsets

class TestStdioMutationSuite {
  private object System {
    def setOut(stream: PrintStream): Unit = ()
  }

  private object Console {
    def withOut[A](stream: PrintStream)(body: => A): A = body
  }

  def capture[A](body: => A): (A, String, String) = {
    val out      = ByteArrayOutputStream()
    val err      = ByteArrayOutputStream()
    val previous = (java.lang.System.out, java.lang.System.err)
    java.lang.System.setOut(PrintStream(out, true, StandardCharsets.UTF_8)) // assert: TestStdioMutation.test-stdio-mutation
    java.lang.System.setErr(PrintStream(err, true, StandardCharsets.UTF_8)) // assert: TestStdioMutation.test-stdio-mutation
    try {
      val value = scala.Console.withOut(out)(                               // assert: TestStdioMutation.test-stdio-mutation
        scala.Console.withErr(err)(body)                                    // assert: TestStdioMutation.test-stdio-mutation
      )
      (value, out.toString(StandardCharsets.UTF_8), err.toString(StandardCharsets.UTF_8))
    } finally {
      java.lang.System.setOut(previous._1) // assert: TestStdioMutation.test-stdio-mutation
      java.lang.System.setErr(previous._2) // assert: TestStdioMutation.test-stdio-mutation
    }
  }

  def importedAndSuppressed(): Unit = {
    val stream = PrintStream(ByteArrayOutputStream())
    setOut(stream)                                                          // assert: TestStdioMutation.test-stdio-mutation
    java.lang.System.setOut(stream) // scalafix:ok TestStdioMutation.test-stdio-mutation
  }

  def safeCalls(): Unit = {
    val stream = PrintStream(ByteArrayOutputStream())
    println("ok")
    java.lang.System.out.println("ok")
    scala.Console.out.println("ok")
    System.setOut(stream)
    Console.withOut(stream)(())
  }
}
