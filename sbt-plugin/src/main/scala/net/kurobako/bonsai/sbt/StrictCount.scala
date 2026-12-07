package net.kurobako.bonsai.sbt

import java.io.ByteArrayOutputStream
import java.io.PrintStream
import java.nio.charset.StandardCharsets.UTF_8
import sbt.internal.util.Appender
import sbt.internal.util.ConsoleAppender
import sbt.internal.util.ConsoleOut
import sbt.util.Level
import sbt.util.Logger
import scalafix.interfaces.ScalafixDiagnostic
import scalafix.interfaces.ScalafixMainCallback
import scalafix.interfaces.ScalafixSeverity

/** What the strict mode would have failed on, which the relaxed mode counts from what the three tools reported. */
private[sbt] object StrictCount {
  case class Counts(compiler: Int, scalafix: Int, analysis: Int) {
    def total: Int = compiler + scalafix + analysis

    def toMap: Map[String, Int] = Map("compiler" -> compiler, "scalafix" -> scalafix, "analysis" -> analysis)
  }

  private val Tag      = """\[bonsai:([a-z0-9-]+)\]\s*$""".r.unanchored
  private val File     = """(/\S+?):\d+:\d+: warning: \[""".r.unanchored
  private val Diff     = """--- (/\S+)\s*$""".r.unanchored
  private val Lint     = """: warning: \[([A-Za-z0-9]+)(?:\.([A-Za-z0-9-]+))?\]""".r.unanchored
  private val Analysis = """bonsai: analysis findings that fail in strict mode: (\d+)""".r.unanchored
  private val Escape   = "\u001B\\[[0-9;]*[A-Za-z]".r

  private val scalafixLog = ByteArrayOutputStream()
  private val analysisLog = ByteArrayOutputStream()

  /** The compiler warnings whose check is fatal and is not kept a warning. */
  def compiler(messages: Seq[String], fatal: Set[String], nonfatal: Set[String]): Int =
    messages.count(message =>
      Tag.findFirstMatchIn(message).exists(found => fatal(found.group(1)) && !nonfatal(found.group(1)))
    )

  /** The lints of scalafix that are not among those kept warnings, which fail in the strict mode, and the files that
    * have a pending rewrite and no such lint, which fail its check.
    */
  def scalafix(output: Seq[String], kept: Set[String]): Int = {
    val lints = output.filter { line =>
      Lint.findFirstMatchIn(line).exists { found =>
        val rule = found.group(1)
        !kept(rule) && !Option(found.group(2)).exists(id => kept(s"$rule.$id"))
      }
    }
    val linted = lints.flatMap(line => File.findFirstMatchIn(line).map(_.group(1))).toSet
    val diffed = output.flatMap(line => Diff.findFirstMatchIn(line).map(_.group(1))).toSet
    lints.size + (diffed -- linted).size
  }

  /** The number the analysis gives on its closing line. */
  def analysis(output: Seq[String]): Int =
    output.flatMap(line => Analysis.findFirstMatchIn(line).map(_.group(1).toInt)).sum

  def line(counts: Counts): String =
    s"bonsai: findings strict mode would have failed on: ${counts.total} " +
      s"(${counts.compiler} compiler plugin, ${counts.scalafix} scalafix, ${counts.analysis} analysis)"

  def reset(): Unit = {
    scalafixLog.reset()
    resetAnalysis()
  }

  def resetAnalysis(): Unit = analysisLog.reset()

  def scalafixOutput(): Seq[String] = lines(scalafixLog)

  def analysisOutput(): Seq[String] = lines(analysisLog)

  /** The appenders to add to the log of the task the displayed key names. */
  def appenders(key: String): Seq[Appender] =
    if (key.split(" / ").exists(_.startsWith("scalafix")))
      Seq(ConsoleAppender("bonsai-scalafix", ConsoleOut.printStreamOut(stream(scalafixLog)), false))
    else Nil

  /** A callback for scalafix that keeps each lint it reports as a warning, and passes every diagnostic on. */
  def callback(previous: ScalafixMainCallback): ScalafixMainCallback = new ScalafixMainCallback {
    override def reportDiagnostic(diagnostic: ScalafixDiagnostic): Unit = {
      if (diagnostic.severity == ScalafixSeverity.WARNING && diagnostic.lintID.isPresent) {
        val id      = diagnostic.lintID.get
        val tag     = Seq(id.ruleName, id.categoryID).filter(_.nonEmpty).mkString(".")
        val message = s"[$tag] ${diagnostic.message}"
        val text    =
          if (diagnostic.position.isPresent) diagnostic.position.get.formatMessage("warning", message)
          else s": warning: $message"
        append(scalafixLog, text)
      }
      previous.reportDiagnostic(diagnostic)
    }
  }

  /** A logger for the forked analysis that shows its lines as they come and keeps them. */
  def analysisLogger: Logger = new Logger {
    def trace(t: => Throwable): Unit                      = ()
    def success(message: => String): Unit                 = ()
    def log(level: Level.Value, message: => String): Unit = {
      val text = message
      append(analysisLog, text)
      if (level == Level.Error) Console.err.println(text) else Console.out.println(text)
    }
  }

  private def append(sink: ByteArrayOutputStream, text: String): Unit = {
    val bytes = (text + "\n").getBytes(UTF_8)
    sink.write(bytes, 0, bytes.length)
  }

  private def stream(sink: ByteArrayOutputStream): PrintStream = PrintStream(sink, true, UTF_8)

  private def lines(sink: ByteArrayOutputStream): Seq[String] =
    Escape.replaceAllIn(sink.toString(UTF_8), "").split("\n").toSeq
}
