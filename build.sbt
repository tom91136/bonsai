import net.kurobako.bonsai.sbt.BonsaiConfiguration
import net.kurobako.bonsai.sbt.Fixtures
import net.kurobako.bonsai.sbt.ManifestLines

// The compiler plugin links against the compiler, so it is built for the latest patch of every minor line from the LTS
// line up, and published for the line. A compiler reads the TASTy of its own and older minor lines, so the analysis is
// built once, for the newest.
lazy val scala3Versions = Seq("3.3.9", "3.4.3", "3.5.2", "3.6.4", "3.7.4", "3.8.4", "3.9.0", "3.10.0")
lazy val scala3Version  = scala3Versions.last
lazy val munitVersion   = "1.3.6"

// The Scala version sbt 2 runs on, which its plugins and what they depend on are built with.
lazy val sbtScalaVersion = "3.8.4"

// The Scala version and the sbt version of the sbt 1 line, whose plugins build with Scala 2.12.
lazy val sbt1ScalaVersion = "2.12.21"
lazy val sbt1Version      = "1.13.1"

// The newest Scala version scalafix publishes its test kit for, which the rules and their fixtures build with.
lazy val scalafixScalaVersion = "3.9.0"

// The oldest patch of a line that its compiler plugin runs in, where it is not the first: the plugin is built against
// the latest patch, and calls compiler methods that earlier patches lack. The scripted test `oldest` runs each plugin in
// its oldest patch and in the one below, so a table that has gone wrong fails it.
lazy val oldestPatches = Map("3.3" -> "3.3.4", "3.7" -> "3.7.4")

def scalaLine(version: String): String = version.split('.').take(2).mkString(".")

def oldestPatch(line: String): String = oldestPatches.getOrElse(line, s"$line.0")

// Everything for the newest Scala version, then the compiler plugin of every other minor line, then the configuration
// reader and the sbt plugin of the sbt 1 line, and back to the versions the build loads with.
lazy val publishLocalSteps =
  ("publishLocal" +: scala3Versions.init.flatMap(version => Seq(s"++$version", "plugin/publishLocal"))) ++
    Seq(s"++$sbt1ScalaVersion", "bonsaiConfig/publishLocal", "sbtBonsai/publishLocal", "reload")

addCommandAlias("publishLocalAll", publishLocalSteps.mkString("; "))

// `update` leaves out the compiler bridge of Scala 2.12, the formatter and scalafix, which are downloaded when they first
// run.
addCommandAlias(
  "resolveAll",
  (scala3Versions.flatMap(version => Seq(s"++$version", "update")) ++
    Seq(s"++$sbt1ScalaVersion", "update", "bonsaiConfig/compile", "reload", "scalafmtSbt", "scalafixAll --help"))
    .mkString("; ")
)

commands ++= InstallLocal.commands(publishLocalSteps)

// The scripted tests build with older lines too, so their compiler plugins are published first. The sbt plugin is then
// tested on each sbt line, and the build returned to the Scala versions it loads with.
addCommandAlias(
  "scriptedAll",
  s"publishLocalAll; sbtBonsai/scripted; ++$sbt1ScalaVersion; sbtBonsai/scripted; reload"
)

// A module that sbt plugins build on is built for the Scala of sbt 2 and, in the subset both compile, of sbt 1.
lazy val sbtLines = Seq(
  crossScalaVersions := Seq(sbtScalaVersion, sbt1ScalaVersion),
  scalacOptions ++=
    (scalaBinaryVersion.value match {
      case "2.12" => Seq("-deprecation", "-Xsource:3", "-Ywarn-unused")
      case _      => Seq("-deprecation", "-Wunused:all")
    })
)

lazy val perLine = Seq(
  crossScalaVersions := scala3Versions,
  crossVersion       := CrossVersion.constant(scalaLine(scalaVersion.value))
)

ThisBuild / organization      := "net.kurobako"
ThisBuild / version           := "0.1.0-SNAPSHOT"
ThisBuild / scalaVersion      := scala3Version
ThisBuild / semanticdbEnabled := true
ThisBuild / semanticdbVersion := scalafixSemanticdb.revision

lazy val analysisConfiguration = taskKey[BonsaiConfiguration.Configuration]("The .bonsai.conf of this build.")
lazy val analysisManifest      = taskKey[File]("Write the whole-build analysis manifest of this build.")
lazy val bonsaiJdk             = settingKey[File]("The JDK home the whole-build analysis reads the classes of first.")
lazy val analyse               = taskKey[Unit]("Run the whole-build analysis over this build.")
lazy val analysisClasspath = taskKey[Unit]("Print the classpath that runs the analysis, for scripts to run it with.")
lazy val analysisArguments =
  taskKey[File]("Write the analysis arguments .bonsai.conf gives this build, one a line, for scripts to run it with.")

lazy val analysedOutputs =
  ScopeFilter(
    inAggregates(LocalRootProject, includeRoot = false) -- inProjects(ruleInput, ruleOutput),
    inConfigurations(Compile, Test)
  )

def classpathOf(entries: Classpath, converter: xsbti.FileConverter, extra: Seq[String] = Nil): String =
  (entries.map(entry => converter.toPath(entry.data).toString) ++ extra).mkString(java.io.File.pathSeparator)

lazy val checkSource   = "plugin/src/main/scala/net/kurobako/bonsai/plugin/Check.scala"
lazy val findingSource = "analysis/src/main/scala/net/kurobako/bonsai/analysis/Finding.scala"
lazy val lintSource    = "java-plugin/src/main/scala/net/kurobako/bonsai/java/LintId.scala"
lazy val ruleSource    = "scalafix/rules/src/main/resources/META-INF/services/scalafix.v1.Rule"
lazy val builtinSource = "scalafix/rules/src/main/resources/META-INF/bonsai/builtin.id"

lazy val lawIds =
  taskKey[Seq[String]]("The ids of the laws of collection chains, which name the checks that report them.")
lazy val javaLawIds =
  taskKey[Seq[String]](
    "The ids of the laws of collection chains that read as Java, which the lints of the Java code use."
  )

def lawIdsOf(accessor: String): Def.Initialize[Task[Seq[String]]] = Def.task {
  val converter = fileConverter.value
  BonsaiIds.laws((Compile / fullClasspath).value.map(entry => converter.toPath(entry.data).toFile), accessor)
}

def ruleIds(root: File): Seq[String] = BonsaiIds.of(root / ruleSource, BonsaiIds.Rules)

lazy val checkIds: Def.Initialize[Task[Seq[String]]] = Def.task {
  val base = (ThisBuild / baseDirectory).value
  BonsaiIds.of(base / checkSource, BonsaiIds.Checks) ++ (collections / lawIds).value
}

lazy val findingIds: Def.Initialize[Task[Seq[String]]] = Def.task {
  val base = (ThisBuild / baseDirectory).value
  BonsaiIds.of(base / findingSource, BonsaiIds.Findings) ++ BonsaiIds.of(base / lintSource, BonsaiIds.Lints) ++
    (collections / javaLawIds).value
}

/** A resource listing the ids the sources spell and the `extra` ids, one a line, so that a plugin cannot drift from
  * them.
  */
def idResource(name: String, extra: Def.Initialize[Task[Seq[String]]], sources: (String, scala.util.matching.Regex)*) =
  Compile / resourceGenerators += Def.task {
    val file = (Compile / resourceManaged).value / s"META-INF/bonsai/$name.id"
    val base = (ThisBuild / baseDirectory).value
    val ids  = sources.flatMap { case (source, pattern) => BonsaiIds.of(base / source, pattern) } ++ extra.value
    IO.write(file, ids.mkString("\n"))
    Seq(file)
  }.taskValue

def idResource(name: String, sources: (String, scala.util.matching.Regex)*): Setting[?] =
  idResource(name, Def.task(Seq.empty[String]), sources *)

lazy val commonSettings = Seq(
  scalacOptions ++= Seq(
    "-no-indent",
    "-deprecation",
    "-Wconf:cat=unchecked:error",
    "-Wconf:name=MatchCaseUnreachable:error",
    "-Wconf:name=PatternMatchExhaustivity:error",
    "-Wnonunit-statement",
    "-Wvalue-discard",
    "-Wunused:all",
    "-Yretain-trees",
    "-language:noAutoTupling"
  ),
  libraryDependencies += "org.scalameta" %% "munit" % munitVersion % Test,
  Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=warn", "--logger=sbt"),
  scalafmtDetailedError := true
)

lazy val coverageReset    = taskKey[Unit]("Delete the coverage measurements and reports of earlier runs.")
lazy val coverageWritable = taskKey[Unit]("Replace the links a cached compile restored among the coverage files.")

/** Measures the tests with scoverage in a forked JVM, so each run's measurements stay out of sbt's own. */
lazy val coverageSettings = Seq(
  coverageReset := Def.uncached {
    val data = coverageDataDir.value
    IO.delete((data * "*").get().filterNot(_.name == "scoverage-data") ++
      (data / "scoverage-data" * "scoverage.measurements.*").get())
  },
  // a cached compile restores its outputs as links to read-only files, and the compiler writes the statements of the
  // code it instruments through the link it finds
  coverageWritable := Def.uncached {
    (coverageDataDir.value ** "*").get().filter(file => java.nio.file.Files.isSymbolicLink(file.toPath)).foreach {
      link =>
        val content = IO.readBytes(link)
        IO.delete(link)
        IO.write(link, content)
    }
  },
  Compile / compile := Def.uncached((Compile / compile).dependsOn(coverageWritable).value),
  Test / fork       := (Test / fork).value || coverageEnabled.value,
  Test / javaOptions ++= (if (coverageEnabled.value) Seq("-Dbonsai.coverage=true") else Nil),
  // sbt 2 restores only the class directory of a cached compile, so the measurements must live inside it
  coverageDataDir := (Compile / classDirectory).value / "scoverage",
  Compile / packageBin / mappings ~= (_.filterNot(_._2.startsWith("scoverage/"))),
  coverageMinimumStmtTotal := 95,
  coverageFailOnMinimum    := true,
  scalacOptions += "-Wconf:msg=Skipping coverage instrumentation:i"
)

// The scripted tests run the plugins in sbt processes of their own, which record into the class directories of this
// build as well. They build with the compiler plugins of every line, so those are published first, and everything is
// published under a version of its own, so that no other build picks up instrumented code.
lazy val coverageVersion = "set ThisBuild / version := (ThisBuild / version).value + \"-coverage\""

// A cached compile restores its class directory as it was, with the measurements of earlier runs, which count
// statements of other code, and their reports, read-only; both are deleted once the build is compiled and before the
// tests measure it afresh.
addCommandAlias(
  "cover",
  ((coverageVersion +: publishLocalSteps.init) ++ Seq(
    "reload",
    coverageVersion,
    "coverage",
    "Test/compile",
    "coverageReset",
    "testFull",
    "sbtBonsai/scripted",
    "coverageReport",
    "coverageOff",
    "reload"
  )).mkString("; ")
)

/** The algebra of collection chains, and the marks of generated code: the laws, costs and generated markers the
  * compiler plugins and the analysis share. The plugin builds on it, so it does not lint it; the whole-build analysis
  * does.
  */
lazy val collections = linted(project.in(file("collections")))
  .settings(
    commonSettings,
    name                                   := "bonsai-collections",
    crossScalaVersions                     := scala3Versions,
    libraryDependencies += "org.scalameta" %% "munit" % munitVersion % Test,
    lawIds                                 := lawIdsOf("ids").value,
    javaLawIds                             := lawIdsOf("javaIds").value
  )

/** The effects of calls to code with no body to read, and what throws: the axioms the compiler plugin and the analysis
  * share. It is free of the compiler, so the plugin bundles it.
  */
lazy val effects = linted(project.in(file("effects")))
  .settings(
    commonSettings,
    name               := "bonsai-effects",
    crossScalaVersions := scala3Versions
  )

/** `.bonsai.conf`, which the sbt plugin and the analysis read alike. It is built with the Scala version of sbt, whose
  * plugins depend on it, and the newer Scala of the analysis reads its TASTy.
  */
lazy val bonsaiConfig = linted(project.in(file("configuration")))
  .settings(
    sbtLines,
    name         := "bonsai-configuration",
    scalaVersion := sbtScalaVersion,
    libraryDependencies ++= Seq(
      "com.typesafe"   % "config" % "1.4.3",
      "org.scalameta" %% "munit"  % munitVersion % Test
    ),
    Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=warn", "--logger=sbt")
  )

/** Helpers the test suites share, such as scratch directories that do not outlive the test JVM. */
lazy val testSupport = linted(project.in(file("test-support")))
  .settings(
    commonSettings,
    name               := "bonsai-test-support",
    crossScalaVersions := scala3Versions,
    publish / skip     := true,
    coverageEnabled    := false
  )

/** Lifts typed Scala 3 trees into the chains of the algebra, for the compiler plugin, which bundles it, and the
  * analysis. It compiles against the compiler of the build.
  */
lazy val lifting = linted(project.in(file("lifting")))
  .dependsOn(collections, effects, testSupport % Test)
  .settings(
    commonSettings,
    perLine,
    name        := "bonsai-lifting",
    Test / fork := true,
    Test / javaOptions +=
      "-Dbonsai.lifting.classpath=" + classpathOf((Test / fullClasspath).value, fileConverter.value),
    libraryDependencies ++= Seq(
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Provided,
      "org.scalameta"  %% "munit"           % munitVersion       % Test
    )
  )

lazy val rules = project.in(file("scalafix/rules"))
  .settings(
    coverageSettings,
    name               := "bonsai-scalafix",
    scalaVersion       := scalafixScalaVersion,
    crossScalaVersions := scala3Versions,
    // The rules run in the Scala library of the scalafix that loads them, which a newer library may lack methods of; the
    // other versions the build switches to, so that the plugin resolves, must not publish them.
    publish / skip      := scalaVersion.value != scalafixScalaVersion,
    publishLocal / skip := scalaVersion.value != scalafixScalaVersion,
    scalacOptions ++= Seq("-deprecation", "-Wunused:all"),
    // The rules lint themselves from their own classes, which a project dependency on itself cannot express.
    ScalafixConfig / products := (Compile / products).value,
    Compile / copyResources   := Nil,
    Compile / products        := {
      val outputs = (Compile / products).value
      IO.delete((Compile / classDirectory).value / "META-INF")
      outputs
    },
    libraryDependencies +=
      ("ch.epfl.scala" %% "scalafix-core" % Versions.scalafixSbt1 % Provided).cross(CrossVersion.for3Use2_13),
    idResource("rules", Def.task(ruleIds((ThisBuild / baseDirectory).value))),
    Compile / resourceGenerators += Def.task {
      val file = (Compile / resourceManaged).value / "META-INF/bonsai/versions.properties"
      IO.write(
        file,
        s"scalafix.version=${_root_.scalafix.sbt.BuildInfo.scalafixVersion}\n" +
          s"scalafix.scalaVersion=$scalafixScalaVersion\n" +
          s"removeUnused.from=${Versions.removeUnusedFrom}\n" +
          s"explicitResultTypes.excluded=${Versions.explicitResultTypesExcluded.mkString(",")}\n"
      )
      Seq(file)
    }.taskValue
  )

lazy val fixtureSettings = Seq(
  scalaVersion    := scalafixScalaVersion,
  publish / skip  := true,
  coverageEnabled := false,
  scalacOptions ++= Seq("-deprecation", "-feature", "-release:17"),
  libraryDependencies += "org.scalameta" %% "munit" % munitVersion
)

// The fixtures hold code that breaks the rules on purpose, so no rule lints them.
lazy val ruleInput = project.in(file("scalafix/input"))
  .disablePlugins(_root_.scalafix.sbt.ScalafixPlugin)
  .settings(fixtureSettings)

lazy val ruleOutput = project.in(file("scalafix/output"))
  .disablePlugins(_root_.scalafix.sbt.ScalafixPlugin)
  .settings(fixtureSettings)

lazy val ruleTests = linted(project.in(file("scalafix/tests")))
  .dependsOn(ruleInput, rules)
  .enablePlugins(_root_.scalafix.sbt.ScalafixTestkitPlugin)
  .settings(
    scalaVersion   := scalafixScalaVersion,
    publish / skip := true,
    Test / fork    := true,
    scalacOptions += "-Wunused:all",
    scalafixTestkitOutputSourceDirectories := (ruleOutput / Compile / sourceDirectories).value,
    scalafixTestkitInputSourceDirectories  := (ruleInput / Compile / sourceDirectories).value,
    scalafixTestkitInputClasspath          := (ruleInput / Compile / fullClasspath).value,
    scalafixTestkitInputScalacOptions      := (ruleInput / Compile / scalacOptions).value,
    scalafixTestkitInputScalaVersion       := (ruleInput / Compile / scalaVersion).value,
    Test / resourceGenerators += Def.task {
      val converter  = fileConverter.value
      val semanticdb = (ruleOutput / Compile / scalacOptions).value.sliding(2).collect {
        case Seq("-semanticdb-target", directory) => directory
      }.toSeq
      val classpath = classpathOf((ruleOutput / Compile / fullClasspath).value, converter, semanticdb)
      val file      = (Test / managedResourceDirectories).value.head / "bonsai-output-classpath.txt"
      IO.write(file, classpath)
      Seq(file)
    }.taskValue
  )

lazy val OldestCompiler = config("oldestcompiler").hide

lazy val plugin = linted(project.in(file("plugin")))
  .dependsOn(lifting % "compile-internal")
  .dependsOn(effects % "compile-internal")
  // The ids of the lints of the Java code, which the checks of the plugin must not be the ids of.
  .dependsOn(javaPlugin % Test, testSupport % Test)
  .settings(
    perLine,
    name := "bonsai-plugin",
    Compile / packageBin / mappings ++=
      (lifting / Compile / packageBin / mappings).value ++ (collections / Compile / packageBin / mappings).value ++
        (effects / Compile / packageBin / mappings).value,
    Compile / packageBin := {
      val packaged      = (Compile / packageBin).value
      val converter     = fileConverter.value
      val original      = converter.toPath(packaged)
      val fingerprinted =
        original.resolveSibling(s"bonsai-plugin-${sbt.io.Hash.toHex(sbt.io.Hash(original.toFile))}.jar")
      java.nio.file.Files.copy(original, fingerprinted, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
      val output = converter.toVirtualFile(fingerprinted)
      Def.declareOutput(output)
      output
    },
    Compile / exportJars := true,
    // The compilers before 3.5 have no replacement for the deprecated `StandardPlugin.init`.
    scalacOptions ++= Seq("-deprecation", "-Wunused:all", "-Wconf:cat=deprecation&msg=StandardPlugin:s"),
    libraryDependencies ++= Seq(
      "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Provided,
      "org.scalameta"  %% "munit"           % munitVersion       % Test,
      "org.ow2.asm"     % "asm"             % "9.10.1"           % Test
    ),
    ivyConfigurations += OldestCompiler,
    libraryDependencies +=
      "org.scala-lang" % "scala3-compiler_3" % oldestPatch(scalaLine(scalaVersion.value)) % OldestCompiler,
    idResource("checks", checkIds),
    idResource(
      "oldest",
      Def.task(Seq(oldestPatch(scalaLine(scalaVersion.value))))
    ),
    Test / fork := true,
    Test / javaOptions ++= {
      val converter = fileConverter.value
      Seq(
        s"-Dbonsai.plugin.jar=${converter.toPath((Compile / packageBin).value)}",
        s"-Dbonsai.chains=${(Test / resourceDirectory).value / "chains"}",
        "-Dbonsai.plugin.classpath=" + classpathOf((Test / fullClasspath).value, converter),
        "-Dbonsai.plugin.oldest=" +
          update.value.select(configurationFilter(OldestCompiler.name)).mkString(java.io.File.pathSeparator)
      )
    }
  )

/** The scalafix configuration of the build without the rules of bonsai, which are built for Scala 3 and cannot run in
  * the scalafix of Scala 2.12; the built-in rules and the settings stay.
  */
def builtinScalafixConfig(root: File, target: File): File = {
  val bonsai = ruleIds(root).toSet
  val file   = target / "scalafix-builtin.conf"
  IO.writeLines(file, IO.readLines(root / ".scalafix.conf").filterNot(line => bonsai(line.trim)))
  file
}

def withoutOnScala212(key: TaskKey[Classpath]): Setting[Task[Classpath]] = key := {
  val own = key.value
  if (scalaBinaryVersion.value == "2.12") Nil else own
}

/** A module linted by bonsai's scalafix rules, which scalafix loads from the sources of this build. The compiler plugin
  * cannot check the modules it is built from or tested with, so these are linted only. The rules are built for Scala 3,
  * so a module built for Scala 2.12 is linted by the built-in rules alone.
  */
def linted(module: Project): Project =
  module.dependsOn(rules % ScalafixConfig).settings(
    coverageSettings,
    allowMismatchScala := true,
    withoutOnScala212(ScalafixConfig / internalDependencyClasspath),
    withoutOnScala212(ScalafixConfig / externalDependencyClasspath),
    scalafixConfig := {
      val own = scalafixConfig.value
      if (scalaBinaryVersion.value == "2.12")
        Some(builtinScalafixConfig((ThisBuild / baseDirectory).value, target.value))
      else own
    }
  )

/** A module linted by bonsai's scalafix rules and checked by its own compiler plugin, with every check an error but the
  * checks .bonsai.conf disables.
  */
def analysed(module: Project): Project = linted(module)
  .dependsOn(plugin % "plugin->compile")
  .settings(
    commonSettings,
    scalacOptions ++= Def.uncached {
      val disabled = (LocalRootProject / analysisConfiguration).value.build.disabled.getOrElse(Set.empty)
      "-P:bonsai:error=*" +: checkIds.value.filter(disabled).sorted.map(id => s"-P:bonsai:disable=$id")
    }
  )

lazy val OldLibrary     = config("oldlibrary").hide
lazy val ScalaJsLibrary = config("scalajslibrary").hide

lazy val analysis = analysed(project.in(file("analysis")))
  .dependsOn(javaPlugin, collections, effects, lifting, bonsaiConfig, testSupport % Test)
  .settings(
    name                                    := "bonsai-analysis",
    Compile / mainClass                     := Some("net.kurobako.bonsai.analysis.CLI"),
    libraryDependencies += "org.scala-lang" %% "scala3-compiler" % scalaVersion.value,
    // The standard library of the oldest line, which builds on it hand the analysis in place of its own.
    ivyConfigurations += OldLibrary,
    libraryDependencies += "org.scala-lang" % "scala3-library_3" % scala3Versions.head % OldLibrary,
    ivyConfigurations += ScalaJsLibrary,
    libraryDependencies += ("org.scala-js" % "scalajs-library_2.13" % "1.21.0" % ScalaJsLibrary).intransitive(),
    // The newest TASTy the analysis reads is the one of its own compiler.
    idResource("scala", Def.task(Seq(scalaVersion.value))),
    // The lints of the Java code are reported as findings of their own, so their ids are published alike.
    idResource("findings", findingIds),
    run / fork := true,
    run / javaOptions += "-Xmx8g",
    Test / fork := true,
    // A suite named Isolated... counts what the whole JVM holds, so it gets a JVM of its own.
    Test / testGrouping := Def.uncached {
      val (isolated, shared) = (Test / definedTests).value.partition(_.name.split('.').last.startsWith("Isolated"))
      val options            = (Test / forkOptions).value
      (Tests.Group("shared", shared, Tests.SubProcess(options)) +:
        isolated.map(test => Tests.Group(test.name, Seq(test), Tests.SubProcess(options)))).filter(_.tests.nonEmpty)
    },
    // Each test runner compiles the suites' fixtures before it is warm, so past half the cores more runners only
    // repeat that work.
    strykerConcurrency := (sys.runtime.availableProcessors / 2).max(1),
    // Stryker compiles mutated copies of the sources, whose mutation switching makes cases unreachable and trips the
    // compiler lints this build makes errors; it lifts -Werror itself, but not errors chosen by -Wconf. It also takes
    // every warning of a failed compile for an error it must trace to a mutant, and gives up on any it cannot.
    scalacOptions := {
      val mutating = (Compile / unmanagedSourceDirectories).value.exists(_.getPath.contains("stryker4s-"))
      if (mutating)
        scalacOptions.value.filterNot(option => option.startsWith("-Wconf:") && option.endsWith(":error")) :+ "-nowarn"
      else scalacOptions.value
    },
    Test / javaOptions +=
      "-Dbonsai.analysis.classpath=" + classpathOf((Test / fullClasspath).value, fileConverter.value),
    Test / javaOptions += "-Dbonsai.analysis.oldlibrary=" +
      update.value.select(configurationFilter(OldLibrary.name)).mkString(java.io.File.pathSeparator),
    Test / javaOptions += "-Dbonsai.analysis.scalajs=" +
      update.value.select(configurationFilter(ScalaJsLibrary.name)).mkString(java.io.File.pathSeparator),
    analysisClasspath := Def.uncached(println(classpathOf((Runtime / fullClasspath).value, fileConverter.value)))
  )

lazy val javaPlugin = linted(project.in(file("java-plugin")))
  .dependsOn(collections, testSupport % Test)
  .settings(
    commonSettings,
    name               := "bonsai-java-plugin",
    crossScalaVersions := scala3Versions,
    // The plugin runs inside the compiler of the build, so it must not drag the compiler of the tools along.
    libraryDependencies += "org.scala-lang" %% "scala3-library" % scalaVersion.value,
    // The nullness lint reads the JSpecify annotations the code of the build writes.
    libraryDependencies += "org.jspecify" % "jspecify" % "1.0.1" % Test,
    // The log-message lint reads the SLF4J logger methods of the code of the build.
    libraryDependencies += "org.slf4j" % "slf4j-api" % "2.0.18" % Test,
    Test / fork                       := true
  )

lazy val sbtBonsai = linted(project.in(file("sbt-plugin")))
  .enablePlugins(SbtPlugin)
  .dependsOn(bonsaiConfig)
  .settings(
    sbtLines,
    name                          := "sbt-bonsai",
    scalaVersion                  := sbtScalaVersion,
    pluginCrossBuild / sbtVersion :=
      (scalaBinaryVersion.value match {
        case "2.12" => sbt1Version
        case _      => sbtVersion.value
      }),
    libraryDependencies += "org.scalameta" %% "munit" % munitVersion % Test,
    // scaladoc reads the TASTy of lm-coursier, whose annotation library is not on the classpath
    Compile / doc / sources := Nil,
    libraryDependencies += {
      val version = scalaBinaryVersion.value match {
        case "2.12" => Versions.scalafixSbt1
        case _      => Versions.scalafix
      }
      Defaults.sbtPluginExtra(
        "ch.epfl.scala" % "sbt-scalafix" % version,
        (pluginCrossBuild / sbtBinaryVersion).value,
        (update / scalaBinaryVersion).value
      )
    },
    Compile / sourceGenerators += Def.task {
      val file = (Compile / sourceManaged).value / "BonsaiArtifacts.scala"
      val base = (ThisBuild / baseDirectory).value
      // The ids each tool accepts, read from the tools themselves so the sbt plugin cannot drift from them.
      val checks = checkIds.value.map(id => s"\"$id\"")
      val fatal  = (BonsaiIds.of(base / checkSource, BonsaiIds.FatalChecks) ++ (collections / lawIds).value)
        .map(id => s"\"$id\"")
      // The lints of the Java code are reported as findings of their own, so their ids are published alike.
      val findings = findingIds.value.map(id => s"\"$id\"")
      val scalafix = ruleIds(base).map(id => s"\"$id\"")
      val builtin  =
        IO.readLines(base / builtinSource).filter(_.nonEmpty).map(line => "\"" + line.replace("\\", "\\\\") + "\"")
      val excluded = Versions.explicitResultTypesExcluded.map(line => s"\"$line\"")
      IO.write(
        file,
        s"""package net.kurobako.bonsai.sbt
           |
           |private object BonsaiArtifacts {
           |  val organization: String       = "${organization.value}"
           |  val version: String            = "${version.value}"
           |  val lines: Seq[String]         = Seq(${scala3Versions.map(version =>
            s"\"${scalaLine(version)}\""
          ).mkString(", ")})
           |  val oldest: Map[String, String] = Map(${oldestPatches.map((line, version) =>
            s"\"$line\" -> \"$version\""
          ).mkString(", ")})
           |  val analysisScala: String      = "$scala3Version"
           |  val checks: Set[String]        = Set(${checks.mkString(", ")})
           |  val fatalChecks: Set[String]   = Set(${fatal.mkString(", ")})
           |  val findings: Set[String]      = Set(${findings.mkString(", ")})
           |  val rules: Seq[String]         = Seq(${scalafix.mkString(", ")})
           |  val builtin: Seq[String]       = Seq(${builtin.mkString(", ")})
           |  val removeUnusedFrom: String   = "${Versions.removeUnusedFrom}"
           |  val resultTypesExcluded: Seq[String] = Seq(${excluded.mkString(", ")})
           |}
           |""".stripMargin
      )
      Seq(file)
    }.taskValue,
    sbtTestDirectory := sourceDirectory.value /
      (scalaBinaryVersion.value match {
        case "2.12" => "sbt-test-sbt1"
        case _      => "sbt-test"
      }),
    scriptedLaunchOpts ++= Seq(
      "-Xmx4g",
      s"-Dbonsai.shared=${sourceDirectory.value / "sbt-test-shared"}",
      s"-Dplugin.version=${version.value}",
      s"-Dbonsai.scalafix.sbt1=${Versions.scalafixSbt1}",
      s"-Dbonsai.oldest=${scala3Versions.map(scalaLine).map(line => s"$line:${oldestPatch(line)}").mkString(",")}",
      s"-Dbonsai.fixtures=${(ThisBuild / baseDirectory).value}"
    ) ++ Seq("sbt.ivy.home", "ivy.home").flatMap(key => sys.props.get(key).map(home => s"-D$key=$home")),
    scriptedBufferLog    := false,
    scriptedDependencies := Def.uncached(Def.taskDyn {
      val tools = scalaBinaryVersion.value match {
        case "2.12" => Seq.empty[ProjectReference]
        case _      => Seq[ProjectReference](rules, plugin, analysis)
      }
      Def.task {
        val _ = (
          publishLocal.all(ScopeFilter(inProjects(tools *))).value,
          (bonsaiConfig / publishLocal).value,
          publishLocal.value
        )
      }
    }.value)
  )

lazy val root = project.in(file("."))
  .disablePlugins(_root_.scalafix.sbt.ScalafixPlugin)
  .aggregate(
    collections,
    effects,
    lifting,
    rules,
    ruleInput,
    ruleOutput,
    ruleTests,
    plugin,
    analysis,
    javaPlugin,
    testSupport,
    bonsaiConfig,
    sbtBonsai
  )
  .settings(
    name                  := "bonsai",
    publish / skip        := true,
    analysisConfiguration := Def.uncached(BonsaiConfiguration.read((ThisBuild / baseDirectory).value / ".bonsai.conf")),
    bonsaiJdk             := (Compile / javaHome).value.getOrElse(ManifestLines.defaultJdk),
    analysisManifest      := Def.uncached {
      val base       = (ThisBuild / baseDirectory).value
      val configured = analysisConfiguration.value
      val fixtures   = Fixtures.fixtures(buildStructure.value)
      val outputs    = Def.task {
        val _ = (compile.value, resources.value)
        (
          thisProject.value.id,
          configuration.value.name == Test.name,
          classDirectory.value,
          unmanagedSources.value,
          resources.value,
          resourceDirectories.value
        )
      }.all(analysedOutputs).value.flatMap { (id, test, classes, sources, resourceFiles, resourceDirs) =>
        val scope = ManifestLines.scope(fixtures, id, test)
        ManifestLines.outputs(id, scope, configured.library(id).getOrElse(false), classes.toString) ++
          ManifestLines.sources(id, scope, sources.map(_.toString)) ++
          ManifestLines.resources(resourceFiles.map(_.toString), resourceDirs.map(_.toString))
      }
      val resourced = ManifestLines.resourced(Def.task(thisProject.value.id).all(analysedOutputs).value)
      val managed   = Def.task((managedSourceDirectories.value.map(_.toString), managedSources.value.map(_.toString)))
        .all(analysedOutputs).value
      val generated = ManifestLines.generated(managed.flatMap(_._1).distinct, managed.flatMap(_._2).distinct)
      val classpath = Def.task {
        val converter = fileConverter.value
        val id        = thisProject.value.id
        (
          id,
          configuration.value.name == Test.name,
          dependencyClasspath.value.map(entry => converter.toPath(entry.data).toString)
        )
      }.all(
        analysedOutputs
      ).value.groupMap(entry => entry._1 -> ManifestLines.scope(fixtures, entry._1, entry._2))(_._3).toSeq.flatMap {
        case ((id, scope), entries) => ManifestLines.classpath(id, scope, entries.flatten.distinct)
      }
      val options = Def.task((thisProject.value.id, scalacOptions.value)).all(analysedOutputs).value
        .flatMap((id, flags) => ManifestLines.options(id, flags)).distinct
      val jdk      = ManifestLines.jdk(bonsaiJdk.value)
      val manifest = target.value / "bonsai" / "manifest.tsv"
      IO.write(
        manifest,
        ManifestLines.render(outputs ++ resourced ++ generated ++ jdk ++ classpath ++ options ++ configured.text, base)
      )
      manifest
    },
    analysisArguments := Def.uncached {
      val base       = (ThisBuild / baseDirectory).value
      val configured = analysisConfiguration.value
      val findings   = findingIds.value.toSet
      val built      = configured.analysis(configured.build)
      val arguments  = Seq("--manifest", analysisManifest.value.toString) ++ built.options(
        findings,
        base / configured.baseline.getOrElse(BonsaiConfiguration.DefaultBaseline),
        base / configured.purity.getOrElse(BonsaiConfiguration.DefaultPurity)
      )
      val file = target.value / "bonsai" / "arguments"
      IO.writeLines(file, arguments)
      file
    },
    analyse := Def.uncached(Def.taskDyn {
      val arguments = IO.readLines(analysisArguments.value) :+ "--error" :+ "*"
      (analysis / Compile / run).toTask(arguments.map(argument => s" \"$argument\"").mkString)
    }.value)
  )
