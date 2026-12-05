#!/usr/bin/env -S scala-cli shebang --server=false
//> using scala 3.8.4
//> using dep com.lihaoyi::ujson:4.4.3
//> using file names.scala
//> using file projects.scala
//> using file packing.scala
//> using file health.scala
//> using file summary.scala
// Checks the community programs' logic: health classification, comparison with the previous run, shard packing.
// usage: test.scala

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.nio.file.Path

val banner = "bonsai: relaxed mode, 176 of 177 analysis rules active"

def output(
    status: String = "ok",
    log: Vector[String] = Vector.empty,
    err: Vector[String] = Vector.empty,
    crash: Vector[String] = Vector.empty,
    runs: Vector[(String, Int)] = Vector.empty,
    findings: Vector[String] = Vector.empty,
    name: String = "p",
    failing: Set[String] = Set.empty,
    manifests: Vector[Manifest] = Vector.empty
): Output = Output(name, status, log, err, crash, runs, failing, findings, manifests)

def module(version: String, id: String, name: String = "m", scope: String = "main"): Scala3Module =
  Scala3Module(id, name, scope, version)

def fromManifests(
    manifests: Vector[Manifest],
    status: String = "failed",
    name: String = "p",
    build: Option[Int] = None
): Output =
  Output(
    name,
    status,
    Vector.empty,
    manifests.flatMap(_.err),
    Vector.empty,
    manifests.flatMap(m => m.exit.map(m.id -> _)),
    manifests.filter(_.out.exists(_.startsWith("error\t"))).map(_.id).toSet,
    manifests.flatMap(_.out).sorted,
    manifests,
    build = build
  )

def kinds(o: Output): Vector[String] = Health.assess(o).map(_.kind)

@main def test(): Unit = {
  var failed                                           = Vector.empty[String]
  def check(name: String)(condition: => Boolean): Unit =
    if (
      !(try condition
      catch { case e: Throwable => println(s"$name: $e"); false })
    ) failed :+= name

  check("a clean ok build is healthy")(kinds(output(log =
    Vector("[info] compiling", banner, "[success] Total time")
  )).isEmpty)
  check("an sbt note from the plugin is not a finding")(
    kinds(output(log = Vector("[info] note: bonsai analyses Scala 3 only and left out src (Scala 2.12.21)"))).isEmpty
  )
  val undefined  = "note: undefined: new io.netty.X # -1: TermRef(TypeRef(NoPrefix,X),<init>) at readTasty"
  val unanalysed =
    "note: /work/A.tasty could not be analysed: dotty.tools.dotc.core.MissingType: Cannot resolve reference to type a.B."
  check("a bare note line is a problem")(kinds(output(log = Vector(banner, "note: something else"))) ==
    Vector("problem"))
  check("a note on an undefined reference is not a failure")(kinds(output(log = Vector(banner, undefined))).isEmpty)
  check("a note on a missing type is not a failure")(kinds(output(err = Vector(unanalysed))).isEmpty)
  check("such notes are listed")(Health.missing(output(log = Vector(banner, undefined, unanalysed, undefined))) ==
    Vector(undefined, unanalysed))
  val library =
    "note: could not read library bodies of fm.common.InputStreamResource in /cache/fm-common_3-1.0.0.jar"
  check("a note on unread library bodies is not a failure")(
    kinds(output(log = Vector(banner, library))).isEmpty
  )
  check("a note on several unread library bodies is not a failure")(
    kinds(output(log = Vector(banner, "note: could not read library bodies of a.B, c.D in /cache/x.jar"))).isEmpty
  )
  check("such notes are listed")(Health.missing(output(log = Vector(banner, library, undefined))) ==
    Vector(library, undefined))
  check("a truncated unread-library note is a problem")(
    kinds(output(log = Vector(banner, "note: could not read library bodies of a.B"))).nonEmpty
  )
  check("a wrong-arity note is still a problem")(kinds(output(log =
    Vector(banner, "note: wrong number of arguments at <no phase> for (x: A): B: C, expected: 1, found: 0")
  )) == Vector("problem"))
  check("an undefined note from another phase is a problem")(
    kinds(output(log = Vector("note: undefined: x # 3: T at typer"))) == Vector("problem")
  )
  check("a note that fails on another error is a problem")(
    kinds(output(log = Vector("note: /work/A.tasty could not be analysed: java.lang.AssertionError: boom"))) ==
      Vector("problem")
  )
  check("a problem line naming a missing type is a problem")(
    kinds(output(log = Vector("problem: /work/A.tasty could not be analysed: dotty.tools.dotc.core.MissingType: x"))) ==
      Vector("problem")
  )
  check("the read-in-runs line is not a clash")(
    kinds(output(err =
      Vector(
        "read in 2 groups: Foo is a class in a.jar and a package in b.jar, which the compiler cannot read together"
      )
    )).isEmpty
  )
  check("the read-in-runs line is not a clash with a prefix")(
    kinds(output(log =
      Vector("[info] read in 3 groups: Foo is a class in a.jar and a package in b.jar")
    )).isEmpty
  )
  check("a clash that fails the analysis is red")(
    kinds(
      output(
        status = "failed",
        log = Vector(
          "Foo is a class in a.jar and a package in b.jar, which the compiler cannot read together, and m, n need both"
        )
      )
    ) == Vector("clash")
  )
  check("an unresolved clash is red")(
    kinds(output(log =
      Vector("Foo is a class and a package on the classpath, which the compiler cannot read together")
    )) == Vector("clash")
  )
  check("a problem line is a problem")(
    kinds(output(err = Vector("problem: class file a.B could not be read: boom"))) == Vector("problem")
  )
  check("the unreadable phrases are problems")(
    Vector("x could not be analysed", "y cannot be unpickled", "z could not be read").forall(l =>
      kinds(output(log = Vector(l))) == Vector("problem")
    )
  )
  check("a build that fails on its own is not bonsai's")(
    kinds(output(
      status = "failed",
      log = Vector(
        "[error] Foo.scala:3:4: Not found: bar",
        "java.lang.StackOverflowError",
        "\tat dotty.tools.dotc.typer.Typer.typed"
      )
    )).isEmpty
  )
  check("a clash is reported")(
    kinds(output(log =
      Vector("Foo is a class in a and a package in b, which the compiler cannot read together, and a, b need both")
    )) == Vector("clash")
  )
  check("a bonsai frame is a crash")(
    kinds(output(log =
      Vector(
        "java.lang.AssertionError: boom",
        "\tat scala.runtime.X.f(X.scala:1)",
        "\tat net.kurobako.bonsai.analysis.Extraction$.read(Extraction.scala:1)"
      )
    )) == Vector("crash")
  )
  check("the crash evidence names the exception")(
    Health.assess(output(log =
      Vector("java.lang.AssertionError: boom", "\tat net.kurobako.bonsai.analysis.X.f(X.scala:1)")
    )).head.evidence.head ==
      "java.lang.AssertionError: boom"
  )
  check("a nonzero analysis exit is a crash")(kinds(output(runs = Vector("m.tsv" -> 1))) == Vector("crash"))
  check("a zero analysis exit is not")(kinds(output(runs = Vector("m.tsv" -> 0))).isEmpty)
  check("an analysis that fails on its findings is healthy")(
    kinds(output(
      status = "failed",
      err = Vector(banner),
      runs = Vector("m.tsv" -> 1),
      failing = Set("m.tsv")
    )).isEmpty
  )
  check("a failing finding of another run explains no exit")(
    kinds(output(
      status = "failed",
      err = Vector(banner),
      runs = Vector("m.tsv" -> 1, "n.tsv" -> 1),
      failing = Set("m.tsv")
    )) == Vector("crash")
  )
  check("a bonsai frame in the analysis' own output is a crash")(
    kinds(output(err =
      Vector(
        banner,
        "java.lang.AssertionError: boom",
        "\tat net.kurobako.bonsai.analysis.Extraction$.read(Extraction.scala:1)"
      )
    )) == Vector("crash")
  )
  check("an uncaught exception in the analysis' own output is a crash")(
    kinds(output(err = Vector(banner, "Exception in thread \"main\" java.lang.OutOfMemoryError: Java heap space"))) ==
      Vector("crash")
  )
  check("the analysis' own output is the evidence of a stop")(
    Health.assess(output(status = "oom", log = Vector("compiling"), err = Vector(banner, "reading"))).head.evidence ==
      Vector("status oom while the analysis was running", banner, "reading")
  )
  check("an uncaught exception after the banner is a crash")(
    kinds(output(log = Vector(banner, "Exception in thread \"main\" java.lang.OutOfMemoryError: Java heap space"))) ==
      Vector("crash")
  )
  check("an uncaught exception before the banner is not")(
    kinds(output(status = "failed", log = Vector("Exception in thread \"main\" java.lang.Error", banner))).isEmpty
  )
  check("a JVM crash of the analysis is a crash")(
    kinds(output(status = "failed", log = Vector(banner), crash = Vector("== /tmp/hs_err_pid1.log"))) == Vector("crash")
  )
  check("a JVM crash before the analysis is not")(
    kinds(output(status = "failed", log = Vector("compiling"), crash = Vector("== /tmp/hs_err_pid1.log"))).isEmpty
  )
  check("a timeout in the analysis is reported")(
    kinds(output(status = "timeout", log = Vector("compiling", banner))) == Vector("stopped")
  )
  check("an oom in the analysis is reported")(kinds(output(status = "oom", log = Vector(banner))) == Vector("stopped"))
  check("a kill in the analysis is reported")(kinds(output(status = "killed", log = Vector(banner))) ==
    Vector("stopped"))
  check("a timeout in the build is not")(kinds(output(status = "timeout", log = Vector("compiling"))).isEmpty)
  check("an oom in the build is not")(kinds(output(status = "oom", log = Vector("compiling"))).isEmpty)
  check("the analysis banner may come from the second run")(
    kinds(output(status = "timeout", err = Vector(banner))) == Vector("stopped")
  )

  val supported                                                     = Vector("3.3.9", "3.4.3", "3.10.0")
  def unsupportedVersions(versions: Vector[String]): Vector[String] =
    Scala3.unsupportedModules(versions.map(module(_, "m")), supported).map(_.version)
  check("a pre-release Scala 3 is unsupported")(unsupportedVersions(Vector("3.3.0-RC2")) == Vector("3.3.0-RC2"))
  check("a Scala 3 line older than the oldest supported is unsupported")(
    unsupportedVersions(Vector("3.0.2", "3.2.2")) == Vector("3.0.2", "3.2.2")
  )
  check("the oldest supported line is supported")(unsupportedVersions(Vector("3.3.5")).isEmpty)
  check("a newer Scala 3 line is supported")(unsupportedVersions(Vector("3.10.0")).isEmpty)
  check("a project without a Scala 3 version is not unsupported")(unsupportedVersions(Vector.empty).isEmpty)
  check("the supported range comes from the versions")(Scala3.range(supported) == Some("3.3 and newer"))

  def row(now: String, before: Option[String]) =
    Row(output(status = now), Vector.empty, before.map(Before(_, Vector.empty)))
  check("ok to failed regresses")(row("failed", Some("ok")).regressed)
  check("ok to not-run regresses")(row("not-run", Some("ok")).regressed)
  check("ok to missing regresses")(row("missing", Some("ok")).regressed)
  check("failed to failed does not")(!row("failed", Some("failed")).regressed)
  check("failed to ok does not")(!row("ok", Some("failed")).regressed)
  check("a new project does not")(!row("failed", None).regressed)
  check("ok to ok is not red")(!row("ok", Some("ok")).red)
  check("ok to an sbt download failure does not regress")(!row(SbtDownloadFailed, Some("ok")).regressed)
  check("an sbt download failure is not red")(!row(SbtDownloadFailed, Some("ok")).red)
  check("a failure makes a row red")(Row(output(), Vector(Failure("problem", Vector("x"))), None).red)

  val oldModule   = module("3.0.2", "u", "u")
  val unsupported = Row(
    output(
      name = "u",
      status = "failed",
      manifests = Vector(Manifest("u", Vector(oldModule), Vector.empty, Vector.empty, None))
    ),
    Vector.empty,
    Some(Before("ok", Vector.empty)),
    unsupported = Vector(oldModule),
    setAside = Vector(Failure("problem", Vector("problem: x")))
  )
  check("an unsupported project is not red")(!unsupported.red)
  check("an unsupported project does not regress")(!unsupported.regressed)

  val oldId      = "old-module"
  val newId      = "new-module"
  val oldM       = module("3.0.2", oldId, "old")
  val newM       = module("3.10.0", newId, "new")
  val oldProblem = "problem: old module broken"
  val newProblem = "problem: new module broken"
  val mixedRow   = rows(
    Iterator(fromManifests(Vector(
      Manifest(oldId, Vector(oldM), Vector(oldProblem), Vector.empty, Some(1)),
      Manifest(newId, Vector(newM), Vector(newProblem), Vector.empty, Some(1))
    ))),
    Map("p" -> Before("ok", Vector.empty)),
    supported
  ).head
  check("a mixed project is not fully unsupported")(!mixedRow.fullyUnsupported)
  check("a mixed project lists its unsupported module")(
    mixedRow.unsupported.map(m => m.name -> m.version) == Vector("old" -> "3.0.2")
  )
  check("a mixed project sets aside the unsupported module's crash")(
    mixedRow.setAside.exists(f => f.kind == "crash" && f.source.contains(oldId)) &&
      mixedRow.setAside.exists(f => f.evidence.contains(oldProblem))
  )
  check("a mixed project counts the supported module's crash")(
    mixedRow.failures.exists(f => f.kind == "crash" && f.source.contains(newId)) &&
      mixedRow.failures.exists(f => f.evidence.contains(newProblem))
  )
  check("a mixed project does not hide its failures")(mixedRow.failures.nonEmpty && mixedRow.red)
  check("a mixed project still regresses on a project-level status change")(mixedRow.regressed)

  def mixedExits(build: Option[Int]) = fromManifests(
    Vector(
      Manifest(oldId, Vector(oldM), Vector.empty, Vector.empty, Some(1)),
      Manifest(newId, Vector(newM), Vector.empty, Vector.empty, Some(0))
    ),
    status = "failed",
    build = build
  )
  val onlyUnsupportedExit = rows(Iterator(mixedExits(Some(0))), Map("p" -> Before("ok", Vector.empty)), supported).head
  check("a set-aside exit with a zero build does not regress or fail a mixed project")(
    onlyUnsupportedExit.failures.isEmpty && !onlyUnsupportedExit.regressed && !onlyUnsupportedExit.red
  )
  val failedBuild = rows(Iterator(mixedExits(Some(1))), Map("p" -> Before("ok", Vector.empty)), supported).head
  check("a non-zero build with a set-aside exit still regresses and is red")(
    failedBuild.failures.isEmpty && failedBuild.setAside.nonEmpty && failedBuild.regressed && failedBuild.red
  )
  val absentBuild = rows(Iterator(mixedExits(None)), Map("p" -> Before("ok", Vector.empty)), supported).head
  check("an absent build code with a set-aside exit still regresses")(
    absentBuild.failures.isEmpty && absentBuild.setAside.nonEmpty && absentBuild.regressed
  )
  val supportedExit = rows(
    Iterator(fromManifests(
      Vector(
        Manifest(oldId, Vector(oldM), Vector.empty, Vector.empty, Some(1)),
        Manifest(newId, Vector(newM), Vector.empty, Vector.empty, Some(1))
      ),
      status = "failed"
    )),
    Map("p" -> Before("ok", Vector.empty)),
    supported
  ).head
  check("a supported module's exit still regresses a mixed project")(supportedExit.regressed && supportedExit.red)

  val runnerRegression = rows(
    Iterator(output(name = "p", status = "runner-error")),
    Map("p" -> Before("ok", Vector.empty)),
    supported
  ).head
  check("a runner-error with no failure regresses and is red")(
    runnerRegression.failures.isEmpty && runnerRegression.setAside.isEmpty &&
      runnerRegression.regressed && runnerRegression.red
  )
  val buildRegression = rows(
    Iterator(output(name = "p", status = "failed", log = Vector("[error] compile"))),
    Map("p" -> Before("ok", Vector.empty)),
    supported
  ).head
  check("a plain build failure with no health failure regresses")(
    buildRegression.failures.isEmpty && buildRegression.setAside.isEmpty && buildRegression.regressed
  )

  val stopped = rows(
    Iterator(fromManifests(
      Vector(
        Manifest(oldId, Vector(oldM), Vector(oldProblem), Vector.empty, Some(1)),
        Manifest(newId, Vector(newM), Vector(newProblem), Vector.empty, Some(1))
      ),
      status = "timeout"
    ).copy(log = Vector("[info] compiling", banner))),
    Map.empty,
    supported
  ).head
  check("a mixed project counts a project-level stop")(stopped.failures.exists(_.kind == "stopped"))

  val allOld = rows(
    Iterator(fromManifests(Vector(
      Manifest(oldId, Vector(oldM), Vector(oldProblem), Vector.empty, Some(1)),
      Manifest(
        "other",
        Vector(module("3.2.2", "other", "other")),
        Vector("problem: other broken"),
        Vector.empty,
        Some(1)
      )
    ))),
    Map("p" -> Before("ok", Vector.empty)),
    supported
  ).head
  check("a project of only unsupported modules is fully unsupported")(allOld.fullyUnsupported)
  check("a project of only unsupported modules counts no failure")(allOld.failures.isEmpty && !allOld.red)
  check("a project of only unsupported modules sets aside its failures")(allOld.setAside.nonEmpty)
  check("a project of only unsupported modules does not regress")(!allOld.regressed)

  val oldStop = rows(
    Iterator(fromManifests(
      Vector(
        Manifest(oldId, Vector(oldM), Vector.empty, Vector.empty, Some(1))
      ),
      status = "timeout"
    ).copy(log = Vector("[info] compiling", banner))),
    Map.empty,
    supported
  ).head
  check("a stop in a fully unsupported project is set aside")(
    oldStop.fullyUnsupported && oldStop.failures.isEmpty && oldStop.setAside.exists(_.kind == "stopped") && !oldStop.red
  )
  val oldNoLibrary = rows(
    Iterator(fromManifests(Vector(
      Manifest(oldId, Vector(oldM), Vector.empty, Vector.empty, Some(1)),
      Manifest("docs", Vector.empty, Vector("problem: docs broken"), Vector.empty, Some(1))
    ))),
    Map.empty,
    supported
  ).head
  check("a no-library manifest's failure in a fully unsupported project is set aside")(
    oldNoLibrary.fullyUnsupported && oldNoLibrary.failures.isEmpty &&
      oldNoLibrary.setAside.exists(_.evidence.contains("problem: docs broken")) && !oldNoLibrary.red
  )

  val noScala = rows(
    Iterator(fromManifests(Vector(Manifest("m", Vector.empty, Vector(newProblem), Vector.empty, Some(1))))),
    Map.empty,
    supported
  ).head
  check("a project with no Scala 3 line stays supported")(
    noScala.unsupported.isEmpty && !noScala.fullyUnsupported && noScala.failures.nonEmpty && noScala.red
  )

  val shared = rows(
    Iterator(fromManifests(Vector(
      Manifest("shared", Vector(oldM, newM), Vector("problem: shared broken"), Vector.empty, Some(1))
    ))),
    Map.empty,
    supported
  ).head
  check("a failure in a manifest with mixed modules cannot be attributed, so counts")(
    !shared.fullyUnsupported && shared.setAside.isEmpty && shared.red &&
      shared.failures.exists(_.evidence.contains("problem: shared broken")) &&
      shared.failures.exists(f => f.kind == "crash" && f.source.contains("shared"))
  )

  val long =
    rows(Iterator(output(status = "failed", log = Vector("problem: x") ++ Vector.fill(50)("tail"))), Map.empty).head
  check("rows judge the whole log and keep its tail")(long.failures.map(_.kind) == Vector("problem") &&
    long.output.log.size == 20)
  check("rows mark a project unsupported by its manifest version")(
    rows(
      Iterator(output(
        name = "u",
        manifests = Vector(Manifest("u", Vector(oldModule), Vector.empty, Vector.empty, None))
      )),
      Map.empty,
      supported
    ).head.unsupported.map(_.version) == Vector("3.0.2")
  )

  check("a regression in the analysis shows the analysis' output")(
    regressionExcerpt(
      rows(
        Iterator(output(status = "failed", log = Vector("compiling"), err = Vector(banner, "java.lang.Error: boom"))),
        Map.empty
      ).head.output
    ) == Vector("status failed", banner, "java.lang.Error: boom")
  )
  check("a regression in the build shows the build's errors")(
    regressionExcerpt(output(status = "failed", log = Vector("compiling", "[error] boom"), err = Vector(banner))) ==
      Vector("status failed", "[error] boom")
  )

  check("the summary lists missing classes by project")(
    render(Vector(Row(output(name = "m"), Vector.empty, None, Vector(undefined))), Vector.empty, None, Int.MaxValue)
      .contains("### m\n\n```text\n" + undefined)
  )

  check("changes see added and removed lines")(
    changes(Vector("a", "b", "c"), Vector("b", "c", "d")) == (Vector("a"), Vector("d"))
  )
  check("changes count duplicates")(changes(Vector("a", "a"), Vector("a")) == (Vector("a"), Vector.empty))
  check("equal findings change nothing")(changes(Vector("a"), Vector("a")) == (Vector.empty, Vector.empty))

  val artifacts =
    """{"artifacts":[
      |{"name":"community-baseline","expired":false,"created_at":"2026-11-10T10:00:00Z","workflow_run":{"id":1,"head_branch":"main"}},
      |{"name":"community-baseline","expired":false,"created_at":"2026-11-11T10:00:00Z","workflow_run":{"id":3,"head_branch":"main"}},
      |{"name":"community-baseline","expired":false,"created_at":"2026-11-12T10:00:00Z","workflow_run":{"id":4,"head_branch":"topic"}},
      |{"name":"community-baseline","expired":true,"created_at":"2026-11-13T10:00:00Z","workflow_run":{"id":5,"head_branch":"main"}},
      |{"name":"community-baseline","expired":false,"created_at":"2026-11-14T10:00:00Z","workflow_run":{"id":6,"head_branch":"main"}}
      |]}""".stripMargin
  check("the newest unexpired main baseline is chosen")(latestBaseline(artifacts, "main", "") == Some("6"))
  check("the running run is skipped")(latestBaseline(artifacts, "main", "6") == Some("3"))
  check("a branch with no baseline has none")(latestBaseline(artifacts, "other", "").isEmpty)
  check("no artifacts, no baseline")(latestBaseline("""{"artifacts":[]}""", "main", "").isEmpty)

  val root                                  = Files.createTempDirectory("community-test")
  def put(path: String, text: String): Unit = {
    val file = root.resolve(path)
    Files.createDirectories(file.getParent)
    Files.writeString(file, text, UTF_8)
  }
  put("out/a/status", "ok\n")
  put("out/a/build.log", s"\u001B[0m$banner\nnote: undefined: x\n")
  put("out/a/timings.tsv", "clone\t1.5\nbuild\t10.0\n")
  put("out/a/sbt-version", "1.9.9\n")
  put("out/a/meta.tsv", "url\thttps://x/y\nbuild\t0\n")
  put("out/a/info/runs.tsv", "m.tsv\t0\t3.2\tpeak_kb=1\n")
  put("out/a/info/m.tsv.err", "problem: y could not be read\n")
  put("out/a/info/m.manifest.tsv.out", "warning\tb\nwarning\ta\n")
  put("out/a/info/runs.tsv", "m.tsv\t0\t3.2\tpeak_kb=1\nn.manifest.tsv\t1\t1.0\tpeak_kb=1\n")
  put("out/a/info/n.manifest.tsv.out", "warning\tc\nerror\td\n")
  put(
    "out/a/manifests/m.tsv",
    "classpath\tm\tmain\t/cache/scala3-library_3-3.3.9.jar\n" +
      "classpath\tm\ttest\t/cache/scala3-library_3-3.10.0.jar\n" +
      "classpath\tm\tmain\t/cache/other.jar\n"
  )
  put("out/b/status", "runner-error:125\n")
  val a = Output.read(root.resolve("out/a"))
  check("a status is read")(a.status == "ok" && Output.read(root.resolve("out/b")).status == "runner-error")
  check("the build exit is read from meta.tsv")(a.build == Some(0))
  check("an absent build exit reads as none")(Output.read(root.resolve("out/b")).build.isEmpty)
  check("an unreadable directory has no status")(Output.read(root.resolve("out/none")).status == "missing")
  check("ansi codes are dropped")(a.log.head == banner)
  check("the analysis exit is read")(a.runs == Vector("m.tsv" -> 0, "n.manifest.tsv" -> 1))
  check("a run that printed a failing finding is read")(a.failing == Set("n.manifest.tsv"))
  check("findings are read sorted")(a.findings == Vector("error\td", "warning\ta", "warning\tb", "warning\tc"))
  check("the Scala 3 versions are read from the manifests")(
    a.modules.map(_.version).distinct.sorted == Vector("3.10.0", "3.3.9")
  )
  check("both logs are searched")(Health.assess(a).flatMap(_.evidence).size == 2)

  put("out/cs/status", "ok\n")
  put("out/cs/manifests/a.manifest.tsv", "classpath\ta\tmain\t/cache/scala3-library_3-3.0.2.jar\n")
  put("out/cs/manifests/b.manifest.tsv", "classpath\tb\tmain\t/cache/scala3-library_3-3.10.0.jar\n")
  put("out/cs/info/runs.tsv", "a.manifest.tsv\t0\t1.0\tpeak_kb=0\n")
  put("out/cs/info/a.manifest.tsv.err", "problem: y\n")
  put("out/cs/info/cs.err", "problem: y\n")
  val csRow =
    rows(Iterator(Output.read(root.resolve("out/cs"))), Map("cs" -> Before("ok", Vector.empty)), supported).head
  check("a cs.err line is project-level even when a manifest repeats it")(
    csRow.failures.exists(_.evidence.contains("problem: y")) && csRow.setAside.isEmpty
  )

  writeBaseline(Vector(a), root.resolve("out"), root.resolve("base"))
  val read = readPrevious(root.resolve("base"))
  check("a baseline reads back")(read.get("a").contains(Before("ok", a.findings, Some("1.9.9"))))
  check("timings travel with it")(seconds(Files.readString(root.resolve("base/a/timings.tsv"))) == 11.5)
  check("a missing baseline is empty")(readPrevious(root.resolve("nowhere")).isEmpty)
  check("the sbt version travels with it")(Files.readString(root.resolve("base/a/sbt-version")).trim == "1.9.9")

  put("out/d/status", s"$SbtDownloadFailed\n")
  put("out/e/status", s"$SbtDownloadFailed\n")
  val earlier =
    Map("d" -> Before("ok", Vector("warning\tkept"), Some("1.5.5")), "e" -> Before("failed", Vector.empty))
  writeBaseline(
    Vector(Output.read(root.resolve("out/d")), Output.read(root.resolve("out/e"))),
    root.resolve("out"),
    root.resolve("kept"),
    earlier
  )
  val kept = readPrevious(root.resolve("kept"))
  check("an sbt download failure keeps the previous baseline")(kept.get("d") == earlier.get("d"))
  check("an sbt download failure keeps the previous sbt version")(
    Files.readString(root.resolve("kept/d/sbt-version")).trim == "1.5.5"
  )
  check("a project without an sbt version in either run has none in its baseline")(
    kept.get("e").flatMap(_.sbtVersion).isEmpty
  )
  val held = Map("b" -> Before("ok", Vector.empty, Some("1.8.2")))
  writeBaseline(Vector(Output.read(root.resolve("out/b"))), root.resolve("out"), root.resolve("held"), held)
  check("a project that recorded no sbt version keeps its previous one")(
    readPrevious(root.resolve("held")).get("b").flatMap(_.sbtVersion).contains("1.8.2")
  )

  put("base/c/sbt-version", "2.0.10\n")
  put("base/x/sbt-version", "1.5.5\n")
  put("base/bad/sbt-version", "1.9.9; rm -rf /\n")
  check("the sbt versions of the planned projects are distinct and sorted")(
    sbtVersions(root.resolve("base"), Vector("c", "a", "bad", "missing")) == Vector("1.9.9", "2.0.10")
  )

  val good = Row(output(name = "g"), Vector.empty, Some(Before("ok", Vector("x"))))
  val bad  = Row(
    output(name = "b", status = "failed", log = Vector("compile error")),
    Vector.empty,
    Some(Before("ok", Vector.empty))
  )
  val sick =
    Row(output(name = "s", findings = Vector("x", "y")), Vector(Failure("problem", Vector("problem: z"))), None)
  val diffs = findingChanges(Vector(good.copy(output = good.output.copy(findings = Vector("x", "w"))), bad, sick))
  check("changes list only the changed projects")(diffs.map(_.name) == Vector("g"))
  val text = render(Vector(good, bad, sick), diffs, Some("7"), Int.MaxValue)
  check("a red run says so")(text.contains("Red: 1 projects with a bonsai health failure and 1 regressions"))
  check("a regression is listed with its log")(text.contains("### b") && text.contains("compile error"))
  check("a failure is listed with its evidence")(text.contains("problem: z"))
  val unchecked = Row(output(name = "u", status = SbtDownloadFailed), Vector.empty, Some(Before("ok", Vector.empty)))
  val withUnchecked = render(Vector(good, unchecked), Vector.empty, Some("7"), Int.MaxValue)
  check("an sbt download failure keeps a run green")(withUnchecked.contains("Green:"))
  check("sbt download failures are counted")(
    withUnchecked.contains("1 projects could not download sbt") &&
      withUnchecked.contains(s"| $SbtDownloadFailed | 1 |")
  )
  check("the summary is ASCII")(text.forall(_ < 128))
  val mixed = render(Vector(good, bad, sick, unsupported), diffs, Some("7"), Int.MaxValue, supported)
  check("unsupported projects do not change the red counts")(
    mixed.contains("Red: 1 projects with a bonsai health failure and 1 regressions")
  )
  check("an unsupported project has its own section")(
    mixed.contains("## Unsupported Scala 3 versions (1)") && mixed.contains("### u") &&
      mixed.contains("Scala 3 3.0.2 is outside what bonsai supports (3.3 and newer)")
  )
  check("an unsupported project's findings are listed informationally")(mixed.contains("problem: x"))
  val mixedText = render(Vector(mixedRow), Vector.empty, Some("7"), Int.MaxValue, supported)
  check("a mixed project lists its unsupported module and version")(
    mixedText.contains("### p") && mixedText.contains("Modules: old (main): 3.0.2")
  )
  check("a mixed project keeps supported failures in the failure section")(
    mixedText.contains("problem: new module broken") &&
      mixedText.contains("Red: 1 projects with a bonsai health failure and 1 regressions")
  )
  check("a mixed project shows set-aside findings informationally")(
    mixedText.contains("problem: old module broken")
  )
  val oldOnlyRow = rows(
    Iterator(fromManifests(Vector(Manifest(oldId, Vector(oldM), Vector.empty, Vector.empty, Some(1))))),
    Map.empty,
    supported
  ).head
  val oldOnlyText = render(Vector(oldOnlyRow), Vector.empty, Some("7"), Int.MaxValue, supported)
  check("a fully unsupported project is not counted as its own build failure")(
    oldOnlyText.contains("the runner): 0.")
  )
  val twoCrashes = Row(output(), Vector(Failure("crash", Vector("a")), Failure("crash", Vector("b"))), None)
  check("a repeated failure kind is printed once")(failureKinds(twoCrashes) == "crash")
  check("an unsupported project alone is green")(
    render(Vector(unsupported), Vector.empty, Some("7"), Int.MaxValue, supported)
      .startsWith("# Community build\n\nGreen")
  )
  check("a green run says so")(render(
    Vector(good),
    Vector.empty,
    Some("7"),
    Int.MaxValue
  ).startsWith("# Community build\n\nGreen"))
  check("no previous run is said")(render(
    Vector(sick),
    Vector.empty,
    None,
    Int.MaxValue
  ).contains("No previous run to compare with"))
  check("the summary is cut to its budget")(render(Vector(good, bad, sick), diffs, Some("7"), 400).length < 600)

  check("names derive from urls")(derivedName("https://github.com/scala/scala3.git") == "scala__scala3")
  check("a list reads as an array or as lines")(
    parseProjects("""[{"url":"a"},{"url":"b"}]""") == parseProjects("{\"url\":\"a\"}\n{\"url\":\"b\"}\n")
  )
  val project = """{"name":"n","url":"https://x/y/z","ref":"r","java":17,"sbt":[]}"""
  check("a good project passes")(projectErrors(parseProjects(project)).isEmpty)
  check("a bad java is caught")(projectErrors(parseProjects(project.replace("17", "9"))).nonEmpty)
  check("a missing url is caught")(projectErrors(parseProjects("""{"ref":"r","java":17}""")).nonEmpty)
  check("a name used twice is caught")(
    projectErrors(parseProjects(s"$project\n$project")).exists(_.contains("2 times"))
  )

  check("projects take about twenty a shard")(shardCount(45, Vector.empty) == 3)
  check("the projects of other profiles keep their shards")(shardCount(45, Vector(30, 1)) == 3)
  check("more projects than the jobs allow fill the jobs left")(shardCount(6000, Vector(1)) == 255)
  check("without timings the shards go by index")(spread(Vector("a", "b", "c", "d", "e"), 2, Map.empty) ==
    Vector(0, 1, 0, 1, 0))
  check("timings balance the shards")(
    packed(Vector(100.0, 90.0, 80.0, 10.0, 10.0, 10.0), 2) == Vector(0, 1, 1, 0, 0, 0)
  )
  check("known timings spread a project the previous run lacked")(
    spread(Vector("a", "b", "c"), 2, Map("a" -> 1000.0, "b" -> 10.0)).distinct.size == 2
  )
  check("timings add up")(seconds("clone\t1.0\nbuild\t2.5\n") == 3.5)

  if (failed.nonEmpty) {
    failed.foreach(name => System.err.println(s"FAILED: $name"))
    sys.exit(1)
  }
  println("community tests passed")
}
