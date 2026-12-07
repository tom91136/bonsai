/*
rule = TestStdioMutation
 */
package fix

import java.io.ByteArrayOutputStream
import java.io.PrintStream

object TestStdioMutation {
  def routeStdio[A](body: => A): A = {
    val out    = PrintStream(ByteArrayOutputStream())
    val err    = PrintStream(ByteArrayOutputStream())
    val before = (System.out, System.err)
    System.setOut(out)
    System.setErr(err)
    try Console.withOut(out)(Console.withErr(err)(body))
    finally {
      System.setOut(before._1)
      System.setErr(before._2)
    }
  }
}
