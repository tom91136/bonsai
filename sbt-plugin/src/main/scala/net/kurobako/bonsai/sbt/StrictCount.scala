package net.kurobako.bonsai.sbt

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import sbt.internal.util.Appender
import sbt.internal.util.ConsoleAppender
import sbt.internal.util.ConsoleOut
import sbt.util.InterfaceUtil.jo2o
import sbt.util.Level
import sbt.util.Logger
import scalafix.interfaces.ScalafixDiagnostic
import scalafix.interfaces.ScalafixMainCallback
import scalafix.interfaces.ScalafixSeverity
import xsbti.Problem
import xsbti.Severity
import xsbti.compile.CompileProgress

// What the strict mode would have failed on, which the relaxed mode counts from what the three tools reported.
private[sbt] object StrictCount {

  /** A finding as a tool reported it, told apart from another by its place and what it says. */
  case class Finding(file: String, line: Int, column: Int, severity: Severity, message: String)

  case class Counts(compiler: Int, scalafix: Int, analysis: Int) {
    def total: Int = compiler + scalafix + analysis

    def toMap: Map[String, Int] = Map("compiler" -> compiler, "scalafix" -> scalafix, "analysis" -> analysis)
  }

  private val Tag      = """\[bonsai:([a-z0-9-]+)\]\s*$""".r.unanchored
  private val File     = """(/\S+?):\d+:\d+: warning: \[""".r.unanchored
  private val Place    = """(/\S+?):(\d+):(\d+): warning: (.*)""".r.unanchored
  private val Diff     = """--- (/\S+)\s*$""".r.unanchored
  private val Lint     = """: warning: \[([A-Za-z0-9]+)(?:\.([A-Za-z0-9-]+))?\]""".r.unanchored
  private val Analysis = """bonsai: analysis findings that fail in strict mode: (\d+)""".r.unanchored
  private val Escape   = "\u001B\\[[0-9;]*[A-Za-z]".r

  private val scalafixLog   = Compat.buffer()
  private val analysisLog   = Compat.buffer()
  private[sbt] val compiled = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()

  /** The finding of a compiler problem, at the place it reports. */
  def of(problem: Problem): Finding = {
    val position = problem.position
    Finding(
      jo2o(position.sourceFile).map(_.getAbsolutePath).orElse(jo2o(position.sourcePath)).getOrElse(""),
      jo2o(position.line).fold(0)(_.toInt),
      jo2o(position.pointer).fold(0)(_.toInt),
      problem.severity,
      problem.message
    )
  }

  /** The findings of the problems that name a bonsai rule, which a compiler printed as `[bonsai:<id>]`. */
  def bonsai(problems: Seq[Problem]): Seq[Finding] =
    problems.filter(problem => Tag.findFirstMatchIn(problem.message).isDefined).map(of)

  /** The findings of the checks that are fatal and are not kept a warning. */
  def compiler(findings: Seq[Finding], fatal: Set[String], nonfatal: Set[String]): Seq[Finding] =
    findings.filter(finding =>
      Tag.findFirstMatchIn(finding.message).exists(found => fatal(found.group(1)) && !nonfatal(found.group(1)))
    )

  /** The lints of scalafix that are not among those kept warnings, which fail in the strict mode, and the files that
    * have a pending rewrite and no such lint, which fail its check.
    */
  def scalafix(output: Seq[String], kept: Set[String]): Seq[Finding] = {
    val lints = output.filter { line =>
      Lint.findFirstMatchIn(line).exists { found =>
        val rule = found.group(1)
        !kept(rule) && !Option(found.group(2)).exists(id => kept(s"$rule.$id"))
      }
    }
    val linted = lints.flatMap(line => File.findFirstMatchIn(line).map(_.group(1))).toSet
    val diffed = output.flatMap(line => Diff.findFirstMatchIn(line).map(_.group(1))).toSet
    val placed = lints.map { line =>
      Place.findFirstMatchIn(line).fold(Finding(line, 0, 0, Severity.Warn, line)) { found =>
        Finding(found.group(1), found.group(2).toInt, found.group(3).toInt, Severity.Warn, found.group(4))
      }
    }
    placed ++ (diffed -- linted).toSeq.map(file => Finding(file, 0, 0, Severity.Warn, "pending rewrite"))
  }

  /** The number the analysis gives on its closing line. */
  def analysis(output: Seq[String]): Int =
    output.flatMap(line => Analysis.findFirstMatchIn(line).map(_.group(1).toInt)).sum

  /** Each finding once, keeping the first of those that share a place and a message. */
  def distinct(findings: Seq[Finding]): Seq[Finding] =
    findings.foldLeft((Vector.empty[Finding], Set.empty[(String, Int, Int, String)])) {
      case ((unique, keys), finding) =>
        val key = (finding.file, finding.line, finding.column, finding.message)
        if (keys(key)) (unique, keys) else (unique :+ finding, keys + key)
    }._1

  /** The counts of a run, which count each compiler and scalafix finding once, by its place and message. */
  def counts(compilerFindings: Seq[Finding], scalafixFindings: Seq[Finding], analysis: Int): Counts =
    Counts(distinct(compilerFindings).size, distinct(scalafixFindings).size, analysis)

  /** The stored findings of files that this run did not compile, in the order the compiler would print them. */
  def unreported(stored: Seq[Finding], compiled: Set[String]): Seq[Finding] =
    distinct(stored)
      .filterNot(finding => compiled(finding.file))
      .sortBy(finding => (finding.file, finding.line, finding.column, finding.message))

  /** A finding in the form the compiler prints a problem: path, line, column, severity, message. */
  def render(finding: Finding): String = {
    val severity = finding.severity match {
      case Severity.Error => "error"
      case Severity.Warn  => "warning"
      case Severity.Info  => "info"
    }
    if (finding.line <= 0) s"${finding.file}: $severity: ${finding.message}"
    else s"${finding.file}:${finding.line}:${finding.column}: $severity: ${finding.message}"
  }

  /** The level a finding is logged at, which is the one of its severity. */
  def level(severity: Severity): Level.Value = severity match {
    case Severity.Error => Level.Error
    case Severity.Warn  => Level.Warn
    case Severity.Info  => Level.Info
  }

  def line(counts: Counts): String =
    s"bonsai: findings strict mode would have failed on: ${counts.total} " +
      s"(${counts.compiler} compiler plugin, ${counts.scalafix} scalafix, ${counts.analysis} analysis)"

  def reset(): Unit = {
    scalafixLog.reset()
    resetAnalysis()
    compiled.clear()
  }

  def resetAnalysis(): Unit = analysisLog.reset()

  /** Records a source the compiler of this run started on, which it therefore reported itself. A Java compiler has no
    * source path to give.
    */
  def recordCompiled(path: String): Unit =
    if (path.nonEmpty) compiled.add(java.nio.file.Paths.get(path).toAbsolutePath.toString)

  /** The sources the compiler of this run compiled, by absolute path. */
  def compiledFiles(): Set[String] = compiled.toArray(Array.empty[String]).toSet

  def scalafixOutput(): Seq[String] = lines(scalafixLog)

  def analysisOutput(): Seq[String] = lines(analysisLog)

  /** The appenders to add to the log of the task the displayed key names. */
  def appenders(key: String): Seq[Appender] =
    if (key.split(" / ").exists(_.startsWith("scalafix")))
      Seq(ConsoleAppender("bonsai-scalafix", ConsoleOut.printStreamOut(Compat.printing(scalafixLog)), false))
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

  /** A progress that records each source the compiler starts on, before the one it wraps reports it. */
  def progress(delegate: CompileProgress): CompileProgress = new CompileProgress {
    override def startUnit(phase: String, unitPath: String): Unit = {
      recordCompiled(unitPath)
      delegate.startUnit(phase, unitPath)
    }

    override def advance(current: Int, total: Int, previousPhase: String, nextPhase: String): Boolean =
      delegate.advance(current, total, previousPhase, nextPhase)

    override def afterEarlyOutput(success: Boolean): Unit = delegate.afterEarlyOutput(success)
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

  private def lines(sink: ByteArrayOutputStream): Seq[String] =
    Escape.replaceAllIn(sink.toString(UTF_8), "").split("\n").toSeq
}
