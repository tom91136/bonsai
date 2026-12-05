#!/usr/bin/env -S scala-cli shebang --server=false
//> using scala 3.8.4
// Runs inside the community image: clones one project, injects bonsai, runs sbt and writes the outputs to /out.
// usage: build.scala <sbt command>...
// environment: PROJECT_URL PROJECT_REF JAVA_MAJOR TIMEOUT_SECONDS BONSAI_VERSION, and optionally PROJECT_TAG, BONSAI_INJECT
// and ANALYSIS_HEAP
// BONSAI_INJECT=no builds the project untouched, as the control of a run.
// PROJECT_TAG is a tag to fetch beside the ref, or ALL to unshallow the clone with every tag, for builds that read git tags.
// sbt runs the commands given, then bonsaiManifest, on JAVA_MAJOR, which the build targets, and exits. The analysis then
// runs once on each manifest, on JDK 25, with the heap the plugin sets unless ANALYSIS_HEAP names another.
// TIMEOUT_SECONDS bounds sbt and the analyses together.

import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.nio.file.StandardOpenOption
import java.time.Instant
import java.util.Locale
import java.util.concurrent.ThreadLocalRandom
import java.util.concurrent.atomic.AtomicBoolean
import scala.jdk.CollectionConverters.*
import scala.util.Try

def required(name: String): String = sys.env.get(name).filter(_.nonEmpty).getOrElse {
  System.err.println(s"build.scala: $name: parameter null or not set")
  sys.exit(1)
}

val out         = Path.of("/out")
val src         = Path.of("/work/src")
val url         = required("PROJECT_URL")
val ref         = required("PROJECT_REF")
val major       = required("JAVA_MAJOR")
val limit       = required("TIMEOUT_SECONDS")
val version     = required("BONSAI_VERSION")
val tag         = sys.env.getOrElse("PROJECT_TAG", "")
val javaHome    = s"/opt/jdk/$major"
val analysisJdk = "/opt/jdk/25"
val task        = "bonsaiManifest"
val heapKey     = "bonsaiAnalysisHeap"
val heapLine    = "\\[info\\]\\s+(\\d+[kKmMgG])".r
val env         = Seq("JAVA_HOME" -> javaHome, "PATH" -> s"$javaHome/bin:${sys.env.getOrElse("PATH", "")}")

def now(): Double = System.nanoTime() / 1e9

def elapsed(a: Double, b: Double): String = "%.1f".formatLocal(Locale.ROOT, b - a)

def write(file: Path, text: String): Unit = Files.writeString(file, text, ISO_8859_1)

def append(file: Path, text: String): Unit =
  Files.writeString(file, text, ISO_8859_1, StandardOpenOption.CREATE, StandardOpenOption.APPEND)

def command(args: Seq[String], stdout: ProcessBuilder.Redirect, stderr: ProcessBuilder.Redirect): Process = {
  val builder = new ProcessBuilder(args.asJava).directory(src.toFile)
  env.foreach((k, v) => builder.environment().put(k, v))
  builder.redirectInput(ProcessBuilder.Redirect.INHERIT).redirectOutput(stdout).redirectError(stderr).start()
}

def to(file: Path): ProcessBuilder.Redirect = ProcessBuilder.Redirect.to(file.toFile)

def appendTo(file: Path): ProcessBuilder.Redirect = ProcessBuilder.Redirect.appendTo(file.toFile)

def exec(args: Seq[String], stdout: ProcessBuilder.Redirect, stderr: ProcessBuilder.Redirect): Int = {
  val process = command(args, stdout, stderr)
  process.waitFor()
}

def capture(args: Seq[String], stderr: ProcessBuilder.Redirect): (Int, Array[Byte]) = {
  val process = command(args, ProcessBuilder.Redirect.PIPE, stderr)
  val bytes   = process.getInputStream.readAllBytes()
  (process.waitFor(), bytes)
}

def inject(): Unit =
  if (!sys.env.get("BONSAI_INJECT").contains("no")) {
    Files.createDirectories(src.resolve("project"))
    write(
      src.resolve("project/bonsai-community.sbt"),
      s"""addSbtPlugin("net.kurobako" % "sbt-bonsai" % "$version")\n"""
    )
    write(src.resolve("bonsai-community.sbt"), s"""ThisBuild / bonsaiAnalysisJavaHome := file("$analysisJdk")\n""")
  }

def stamp(log: Path, stamped: Path, stop: AtomicBoolean): Unit = {
  val sink             = Files.newOutputStream(stamped)
  val input            = Files.newInputStream(log)
  val buffer           = new java.io.ByteArrayOutputStream()
  val chunk            = new Array[Byte](65536)
  def drain(): Boolean = {
    val n = input.read(chunk)
    if (n <= 0) false
    else {
      for (i <- 0 until n)
        if (chunk(i) == '\n') {
          val seconds = Instant.now()
          sink.write(f"${seconds.getEpochSecond}.${seconds.getNano / 1000}%06d ".getBytes(ISO_8859_1))
          buffer.writeTo(sink)
          sink.write('\n')
          buffer.reset()
        } else buffer.write(chunk(i).toInt)
      true
    }
  }
  try {
    while (!stop.get()) if (!drain()) Thread.sleep(50)
    while (drain()) ()
  } finally {
    input.close()
    sink.close()
  }
}

def manifestName(file: Path): String =
  file.toString.replaceFirst("^/work/src/", "").replace("/", "__").replaceFirst("^\\.", "_")

def peakKb(pid: Long): Long =
  Try {
    Files.readAllLines(Path.of(s"/proc/$pid/status"), ISO_8859_1).asScala
      .find(_.startsWith("VmHWM"))
      .map(_.split("\\s+")(1).toLong)
      .getOrElse(0L)
  }.getOrElse(0L)

def samplePeak(process: Process, deadline: Double): (Long, Boolean) = {
  var peak = 0L
  while (process.isAlive && now() < deadline) {
    peak = peak.max(peakKb(process.pid))
    process.waitFor(1, java.util.concurrent.TimeUnit.SECONDS)
  }
  val late = process.isAlive
  if (late) {
    process.destroy()
    if (!process.waitFor(30, java.util.concurrent.TimeUnit.SECONDS)) process.destroyForcibly()
  }
  (peak, late)
}

def analysisHeap(log: Path): String = sys.env.get("ANALYSIS_HEAP").filter(_.nonEmpty).orElse {
  Files.readAllLines(log, ISO_8859_1).asScala.reverseIterator.collectFirst { case heapLine(heap) => heap }
}.getOrElse("6g")

def statusOf(code: Int, oom: Long): String = code match {
  case _ if code != 124 && oom > 0 => "oom"
  case 0                           => "ok"
  case 124                         => "timeout"
  case 137                         => "killed"
  case _                           => "failed"
}

def readOr(file: String, default: String): String = Try(Files.readString(Path.of(file), ISO_8859_1)).getOrElse(default)

def launcherDownloadFailed(log: Path, offset: Long): Boolean = Try {
  val channel = FileChannel.open(log, StandardOpenOption.READ)
  try {
    val size = (channel.size() - offset).max(0L).min(Int.MaxValue.toLong).toInt
    val buf  = ByteBuffer.allocate(size)
    channel.position(offset)
    while (buf.hasRemaining && channel.read(buf) > 0) ()
    val text = new String(buf.array(), 0, buf.position(), ISO_8859_1)
    text.contains("[launcher] xsbt.boot.internal.shaded.coursier.error.ResolutionError$CantDownloadModule") ||
    text.contains("[launcher] could not retrieve sbt")
  } finally channel.close()
}.getOrElse(false)

def runSbt(sbt: Seq[String], log: Path, deadline: Double): (Int, Boolean) = {
  val pauses     = Seq(15, 30, 60)
  var attempt    = 0
  var code       = 0
  var downloaded = true
  var done       = false
  while (!done) {
    val offset    = Files.size(log)
    val remaining = (deadline - now()).toInt.max(1)
    code = exec(
      Seq("timeout", "-k", "30", remaining.toString, "sbt", "--server", "--batch") ++ sbt ++ Seq(task, s"show $heapKey"),
      appendTo(log),
      appendTo(log)
    )
    downloaded = code == 0 || !launcherDownloadFailed(log, offset)
    if (downloaded || attempt >= pauses.size) done = true
    else {
      val pause = pauses(attempt) + ThreadLocalRandom.current().nextInt(15)
      if (deadline - now() <= pause + 60) done = true
      else {
        append(log, s"[bonsai] sbt launcher download failed; retrying in ${pause}s\n")
        Thread.sleep(pause * 1000L)
        attempt += 1
      }
    }
  }
  (code, !downloaded)
}

def sbtVersion(): Option[String] = Try {
  val properties = new java.util.Properties()
  val reader     = Files.newBufferedReader(src.resolve("project/build.properties"), ISO_8859_1)
  try properties.load(reader)
  finally reader.close()
  properties.getProperty("sbt.version", "").trim
}.toOption.filter(_.nonEmpty)

@main def build(sbt: String*): Unit = {
  Files.createDirectories(out)
  val timings = out.resolve("timings.tsv")
  write(timings, "")
  val t0 = now()
  Files.createDirectories(src)
  val cloneLog = out.resolve("clone.log")
  val devNull  = ProcessBuilder.Redirect.DISCARD
  val inherit  = ProcessBuilder.Redirect.INHERIT
  exec(Seq("git", "init", "-q"), inherit, inherit)
  exec(Seq("git", "remote", "add", "origin", url), inherit, inherit)
  val cloned =
    exec(Seq("git", "-c", "safe.directory=*", "fetch", "-q", "--depth", "1", "origin", ref), inherit, to(cloneLog)) ==
      0 &&
      exec(Seq("git", "checkout", "-q", "FETCH_HEAD"), inherit, appendTo(cloneLog)) == 0
  if (!cloned) {
    write(out.resolve("status"), "clone-failed\n")
    sys.exit(0)
  }
  val commit = new String(capture(Seq("git", "rev-parse", "HEAD"), inherit)._2, ISO_8859_1).stripTrailing()
  if (tag == "ALL") exec(Seq("git", "fetch", "-q", "--unshallow", "--tags", "origin"), inherit, appendTo(cloneLog))
  else if (tag.nonEmpty)
    exec(
      Seq("git", "fetch", "-q", "--depth", "1", "origin", s"refs/tags/$tag:refs/tags/$tag"),
      inherit,
      appendTo(cloneLog)
    )
  val t1 = now()
  append(timings, s"clone\t${elapsed(t0, t1)}\n")

  inject()
  sbtVersion().foreach(v => write(out.resolve("sbt-version"), s"$v\n"))

  val log  = out.resolve("build.log")
  val stop = new AtomicBoolean(false)
  write(log, "")
  val stamper = new Thread(() => stamp(log, out.resolve("build.ts.log"), stop))
  stamper.start()
  val deadline = t1 + limit.toDouble
  val (code, sbtMissing) = runSbt(sbt, log, deadline)
  val t2 = now()
  stop.set(true)
  stamper.join()
  append(timings, s"build\t${elapsed(t1, t2)}\n")

  Files.createDirectories(out.resolve("manifests"))
  Files.createDirectories(out.resolve("info"))
  val (_, found) = capture(
    Seq("find", src.toString, "-path", "*/target/*", "-path", "*/bonsai/manifest.tsv", "-print0"),
    ProcessBuilder.Redirect.INHERIT
  )
  val heap     = analysisHeap(log)
  var toolCp   = ""
  var analysed = Vector.empty[(String, Int)]
  new String(found, ISO_8859_1).split('\u0000').filter(_.nonEmpty).foreach { name =>
    val file = Path.of(name)
    val id   = manifestName(file)
    Files.copy(file, out.resolve("manifests").resolve(id), StandardCopyOption.REPLACE_EXISTING)
    if (toolCp.isEmpty) {
      val coordinate = s"net.kurobako:bonsai-analysis_3:$version"
      toolCp = new String(
        capture(Seq("cs", "fetch", "--classpath", "-r", "ivy2Local", coordinate), to(out.resolve("info/cs.err")))._2,
        ISO_8859_1
      ).replaceAll("\n+$", "")
    }
    if (toolCp.nonEmpty && now() < deadline) {
      val started = now()
      val process = command(
        Seq(
          s"$analysisJdk/bin/java",
          "-Xss1g",
          s"-Xmx$heap",
          "-cp",
          toolCp,
          "net.kurobako.bonsai.analysis.CLI",
          "--manifest",
          name,
          "--mode",
          "relaxed",
          "--info"
        ),
        to(out.resolve(s"info/$id.out")),
        to(out.resolve(s"info/$id.err"))
      )
      val (peak, late) = samplePeak(process, deadline)
      val exit         = if (late) 124 else process.waitFor()
      analysed :+= id -> exit
      append(out.resolve("info/runs.tsv"), s"$id\t$exit\t${elapsed(started, now())}\tpeak_kb=$peak\n")
    }
  }
  append(timings, s"analysis\t${elapsed(t2, now())}\n")

  val oom = readOr("/sys/fs/cgroup/memory.events", "0").linesIterator
    .collectFirst { case l if l.startsWith("oom_kill ") => l.stripPrefix("oom_kill ") }
    .flatMap(_.toLongOption)
    .getOrElse(0L)
  val failed = if (code != 0) code else analysed.collectFirst { case (_, exit) if exit != 0 => exit }.getOrElse(0)
  val status = if (sbtMissing) "sbt-download-failed" else statusOf(failed, oom)
  write(out.resolve("status"), s"$status\n")

  write(
    out.resolve("meta.tsv"),
    s"""url\t$url
       |ref\t$ref
       |commit\t$commit
       |java\t$major
       |bonsai\t$version
       |sbt\t${sbt.mkString(" ")}
       |analysis_heap\t$heap
       |build\t$code
       |exit\t$failed
       |oom_kill\t$oom
       |""".stripMargin
  )
  write(out.resolve("peak-memory-bytes"), readOr("/sys/fs/cgroup/memory.peak", ""))

  val reportable = "^(error|warning|info)\t".r
  val sources    = log +: analysed.map((id, _) => out.resolve(s"info/$id.out"))
  val report     = sources.flatMap { file =>
    val lines = Files.lines(file, ISO_8859_1)
    try lines.iterator.asScala.filter(l => reportable.findFirstIn(l).isDefined || l.contains("[bonsai:")).toVector
    finally lines.close()
  }
  write(out.resolve("report.txt"), report.map(_ + "\n").mkString)

  if (status != "ok") {
    val crash = out.resolve("crash.txt")
    write(crash, "")
    val (_, hs) = capture(
      Seq("find", "/", "-xdev", "-name", "hs_err_pid*.log", "-newer", cloneLog.toString, "-print"),
      devNull
    )
    new String(hs, ISO_8859_1).linesIterator.foreach { file =>
      append(crash, s"== $file\n")
      exec(Seq("cat", file), appendTo(crash), inherit)
    }
    append(crash, "== tail of build.log\n")
    exec(Seq("tail", "-n", "200", log.toString), appendTo(crash), inherit)
    analysed.foreach { (id, _) =>
      append(crash, s"== tail of $id.err\n")
      exec(Seq("tail", "-n", "200", out.resolve(s"info/$id.err").toString), appendTo(crash), inherit)
    }
  }
}
