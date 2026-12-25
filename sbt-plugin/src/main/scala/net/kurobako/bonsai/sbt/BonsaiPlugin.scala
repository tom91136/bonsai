package net.kurobako.bonsai.sbt

import com.typesafe.config.ConfigFactory
import java.util.regex.Pattern
import lmcoursier.CoursierDependencyResolution
import sbt.*
import sbt.Keys.*
import sbt.internal.inc.Analysis
import sbt.librarymanagement.DependencyResolution
import scalafix.sbt.ScalafixPlugin
import scalafix.sbt.ScalafixPlugin.autoImport.*
import xsbti.Problem

/** Wires bonsai's scalafix rules, compiler plugin checks and whole-build analysis into every project, with defaults
  * that warn in the relaxed mode and fail in the strict mode.
  *
  * `.bonsai.conf` at the root of the build sets the defaults of the keys, for the build at its top level and for a
  * project under `projects.<id>`, so a build configured there alone still loads without the plugin:
  * {{{
  * disabled   = [PackageNaming]
  * errors     = [local-throw]
  * nonfatal   = []
  * wildcards  = 2
  * option-fold = fold
  * baseline  = bonsai-baseline.tsv
  * purity     = bonsai-purity.tsv
  * effects    { "demo.*.core" = [], "demo.io" = [input, output] }
  * concurrent = [demo.WorkerPool.parallelFor]
  * hot        = [demo.kernel.**, "!**.*Suite"]
  * reflective = [demo.rendered.*]
  * intended   = ["demo.*.Execute*=demo.*.Render*"]
  * tiers      = [demo]
  * checked    = [demo.constraint.where]
  * bounded    = [{ member = "demo.Encoding.operands", max = 4, reason = "an instruction has at most four operands" }]
  * nesting    { depth = 2, damping = 1, size = 200 }
  * excluded-modules = [docs]
  * projects.api { library = true }
  * }}}
  *
  * `excluded-modules` lists the ids of modules bonsai leaves out, such as a module that does not compile. A listed
  * module gets no compiler plugin and is not analysed, while the other modules are analysed as before. An id the build
  * does not have fails the load.
  *
  * `bounded` lists members, by qualified name glob as for `hot`, whose collections hold at most `max` elements, so the
  * complexity rules count their loops as constant; a `reason` is required, and an entry that matches no collection is
  * reported as `unused-bound`.
  *
  * `nesting` tunes the `nesting` rule, which suggests the type or helper only one other type uses be nested in it, and
  * a nested type that uses nothing of its parent be moved out: `depth` is the deepest nesting a move may create, one
  * level less when it crosses files, `damping` the number of declarations of the new owner that must use what moves,
  * and `size` the most lines a moved type, or a group of helpers moving together, may have. The rule runs only when the
  * file has this block, and a key left out takes the analysis' default.
  *
  * `intended` lists pairs of qualified name globs, written `<glob>=<glob>` and matched as for `hot`, whose copies are
  * meant, such as the execute and render instances of one operation or unrelated bit layouts that look alike.
  * `duplicate-code` and `near-duplicate-code` drop a group of copies, and `duplicate-shape` a group of types, when
  * every two of its members, by the type holding the copy, are an intended pair in either order.
  *
  * `tiers` lists packages, such as `org.example`, that span several modules; plain `private` cannot express access
  * across a module boundary, so `package-private` allows qualifying with one of them.
  *
  * `text` configures rules over every file git sees, whatever its language, which `bonsaiAnalyse` checks. Globs match
  * the path from the build root with a leading slash, and `**` crosses directories; every rule takes `files`, `exclude`
  * and a `level` of `error`, the default, `warning` or `info`; and a line containing `bonsai:ignore <rule id>` exempts
  * itself and the line after it:
  * {{{
  * text {
  *   exclude  = ["**.min.js"]
  *   terms    = [{ words = [plan], files = ["**.{scala,md}"] }]
  *   patterns = [{ pattern = "\\bUINT64_C\\b", message = "write uint64_t{n}", files = ["**.cpp"] }]
  *   binary   = { level = warning }
  *   licences = { files = ["**.scala"] }
  *   preceded = [{ pattern = "^TEST_CASE\\(", message = "put a blank line before a test case" }]
  *   followed = [{ pattern = "^#include\\b", neutral = "^#", message = "put a blank line after the includes" }]
  * }
  * }}}
  * Their rule ids are `forbidden-term`, `forbidden-pattern`, `binary-file`, `licence-notice`, `blank-line-before` and
  * `blank-line-after`; `followed` blocks go on through lines its `pattern`, `continues` or `neutral` matches.
  * `licences` reports a licence notice written out in a source file, by default of any usual language, where the
  * licence belongs in a resource beside the sources; the terms rule leaves licence notices out of its search. A source
  * file that a text `exclude` names whole is reported as `excluded-source`.
  *
  * `@SuppressWarnings(Array("bonsai:<id>"))` on an enclosing definition suppresses a check or analysis rule, and
  * `"bonsai"` all of them. An expression takes it ascribed, as `expr: @SuppressWarnings(Array("bonsai:<id>"))`.
  * `@nowarn("msg=bonsai:<id>")` suppresses the compiler plugin's checks too, but the compiler sees no warning of an
  * analysis rule for it to suppress, and a build without bonsai sees none at all, so it reports the `@nowarn` under
  * `-Wunused:nowarn`. The `nowarn-suppression` check flags it.
  */
object BonsaiPlugin extends AutoPlugin {
  override def requires: Plugins      = ScalafixPlugin
  override def trigger: PluginTrigger = allRequirements

  object autoImport {
    object BonsaiMode {
      case object Relaxed extends BonsaiMode
      case object Strict  extends BonsaiMode
      case object Audit   extends BonsaiMode

      val values: Seq[BonsaiMode] = Seq(Relaxed, Strict, Audit)
    }

    sealed trait BonsaiMode

    val bonsaiMode: SettingKey[BonsaiMode] = settingKey[BonsaiMode](
      "Relaxed warns; Strict fails on the checks, scalafix rules and fatal analysis rules not in bonsaiNonfatal, " +
        "whether or not the build fails on compiler warnings. Audit compiles whatever the checks find, then reports " +
        "them with the analysis and fails as Strict would, apart from scalafix, which only warns. Defaults to " +
        "BONSAI_MODE, else Strict when CI is set. A build that fails on compiler warnings does not fail on a finding " +
        "in Relaxed or Audit"
    )
    val bonsaiDisabled: SettingKey[Set[String]] =
      settingKey[Set[String]]("Compiler plugin checks, analysis rules and scalafix rules left out, by id")
    val bonsaiEnabledRules: SettingKey[Set[String]] =
      settingKey[Set[String]]("Opt-in scalafix rules run, by id; disabling a rule wins over enabling it")
    val bonsaiErrors: SettingKey[Set[String]] =
      settingKey[Set[String]]("Compiler plugin checks and analysis rules that fail in every mode, by id")
    val bonsaiNonfatal: SettingKey[Set[String]] =
      settingKey[Set[String]]("Compiler plugin checks, analysis rules and scalafix rules that never fail, by id")
    val bonsaiWildcards: SettingKey[Int]     = settingKey[Int]("Positional wildcards a case class pattern may carry")
    val bonsaiOptionFold: SettingKey[String] = settingKey[String](
      "How the compiler plugin spells the default of an option: fold for o.fold(d)(f), the default, or " +
        "map-get-or-else for o.map(f).getOrElse(d)"
    )
    val bonsaiBaseline: SettingKey[File] = settingKey[File]("Analysis findings recorded here report without failing")
    val bonsaiLibrary: TaskKey[Boolean]  = taskKey[Boolean](
      "Whether other builds use this project's public API, so the analysis counts it as used. " +
        "Defaults to whether the project is published and declares licences, developers or a homepage, or has no main class"
    )
    val bonsaiPurity: SettingKey[File] =
      settingKey[File]("Methods recorded here as pure fail the analysis once they are not")
    val bonsaiJdk: SettingKey[File] =
      settingKey[File]("The JDK home the build targets, whose classes the analysis reads before any other")
    val bonsaiAnalysisJavaHome: SettingKey[File] = settingKey[File](
      "The JDK home the analysis runs on, which must be 17 or later; the JDK sbt runs on by default"
    )
    val bonsaiEffects: SettingKey[Map[String, Set[String]]] = settingKey[Map[String, Set[String]]](
      "Kinds of effects (reads, writes, input, output, random, unknown) the methods of a package or class may have, by " +
        "its qualified name, with * for any one name; the most specific entry decides"
    )
    val bonsaiGenerated: SettingKey[Set[String]] = settingKey[Set[String]](
      "Globs of sources the build generates, such as **/src/generated/**, which the analysis labels as generated; " +
        "every source is checked by default"
    )
    val bonsaiGeneratedDisabled: SettingKey[Set[String]] = settingKey[Set[String]](
      "Rules not reported over generated code, by id, or * for all of them; none by default"
    )
    val bonsaiConcurrent: SettingKey[Set[String]] =
      settingKey[Set[String]]("Methods, by qualified name, that run the functions passed to them on other threads")
    val bonsaiHot: SettingKey[Set[String]] = settingKey[Set[String]](
      "Globs of the classes and objects whose code runs hot, by qualified name, with * for one name segment and ** " +
        "for any number, and ! before a glob leaving out what it matches; boxing-fold, megamorphic-call, " +
        "regex-in-def, tuple-destructure-in-loop, literal-table-in-def on tables of up to four constants, and " +
        "invariant-in-loop on matches whose arms vary, report only in them, while unspecialised-function and " +
        "lambda-trait leave out classes a ! glob matches and hot ones respectively"
    )
    val bonsaiReflective: SettingKey[Set[String]] = settingKey[Set[String]](
      "Globs of the classes and objects, by qualified name as for bonsaiHot, that code outside the sources names, " +
        "as text compiled later or reflection does; they and their public members are used"
    )
    val bonsaiIntended: SettingKey[Set[String]] = settingKey[Set[String]](
      "Pairs of globs written <glob>=<glob>, matched as for bonsaiHot, of types whose copies or likeness are meant; " +
        "duplicate-code, near-duplicate-code and duplicate-shape leave out groups whose members are all such pairs"
    )
    val bonsaiTiers: SettingKey[Set[String]] = settingKey[Set[String]](
      "Packages that span several modules, which package-private allows as the qualifier of private"
    )
    val bonsaiChecked: SettingKey[Set[String]] = settingKey[Set[String]](
      "Refinement types, by qualified name, whose checked extensions and overloads a conversion can bypass, and whose " +
        "inferred refinements the compiler plugin reports"
    )
    val bonsaiNesting: SettingKey[Map[String, Int]] = settingKey[Map[String, Int]](
      "Limits of the nesting rule by name: depth, damping and size; a limit left out takes the analysis' default"
    )
    val bonsaiBounded: SettingKey[Vector[(String, Int, String)]] = settingKey[Vector[(String, Int, String)]](
      "Members, as (qualified name glob matched as for bonsaiHot, largest number of elements, reason), whose " +
        "collections hold at most that many elements, which the complexity rules count as constants"
    )
    val bonsaiAnalysisHeap: SettingKey[String] =
      settingKey[String]("The largest heap the forked analysis may take, as -Xmx takes it, such as 4g")
    val bonsaiManifest: TaskKey[File] =
      taskKey[File]("Compile this project and the projects it aggregates and write the manifest the analysis reads")
    val bonsaiAnalyse: TaskKey[Unit] = taskKey[Unit]("Analyse this project and the projects it aggregates as one build")
    val bonsaiAnalyseInfo: TaskKey[Unit] =
      taskKey[Unit]("Analyse this project and the projects it aggregates as one build, including info findings")
    val bonsaiStrictCounts: TaskKey[Map[String, Int]] = taskKey[Map[String, Int]](
      "The findings strict mode would fail on, by tool, as the last bonsaiCheck, scalafix check or analysis reported them"
    )
    val bonsaiStoredFindings: TaskKey[Seq[String]] = taskKey[Seq[String]](
      "The stored findings of files this run did not report, in the form bonsaiCheck lists them"
    )
    val bonsaiBaselineWrite: TaskKey[File] = taskKey[File]("Record the current analysis warnings in bonsaiBaseline")
    val bonsaiPurityWrite: TaskKey[File]   =
      taskKey[File]("Record the methods of main code that are pure in bonsaiPurity")
  }

  import autoImport.*

  private val bonsaiPrepared = taskKey[Option[Prepared]]("The manifest of the build and what the analysis needs to run")

  private val Organization = BonsaiArtifacts.organization
  private val Version      = BonsaiArtifacts.version

  // Every check the compiler plugin knows.
  private val Checks: Set[String] = BonsaiArtifacts.checks

  // The built-in entries are the rule names scalafix provides, their bans, which each contain a dot and name the lints
  // the ban reports after a |, their settings, which each contain =, and the compiler options RemoveUnused reads, which
  // each start with -. A ? before a rule name makes it opt-in.
  private val Settings = BonsaiArtifacts.builtin.filter(line => !line.startsWith("-") && line.contains('='))
  private val Entries  = BonsaiArtifacts.builtin.diff(CompilerOptions.UnusedOptions ++ Settings)
  private val Named    = Entries.filterNot(_.contains('|')).map(_.stripPrefix("?"))
  private val BanTable: Seq[(String, Seq[String])] = Entries.filter(_.contains('|')).map { line =>
    val (setting, lints) = line.span(_ != '|')
    setting -> lints.drop(1).split(',').toSeq.map(lint => s"${setting.takeWhile(_ != '.')}.$lint")
  }
  private val Bans               = BanTable.flatMap(_._2)
  private val BanLints           = BanTable.flatMap { case (_, lints) => lints.map(_ -> lints) }.toMap
  private val OptIn: Set[String] = BonsaiArtifacts.builtin.filter(_.startsWith("?")).map(_.drop(1)).toSet

  /** Every scalafix rule, in the order they run, with the built-in ones last. */
  val Rules: Seq[String] = BonsaiArtifacts.rules ++ Named

  // Every analysis rule.
  private val Findings: Set[String] = BonsaiArtifacts.findings

  private val bonsaiScalafixConfig =
    taskKey[File]("Write the scalafix configuration of the selected rules").withRank(KeyRanks.Invisible)
  private val bonsaiScalafixCheck =
    taskKey[Unit]("Run scalafix --check, which only warns on failure outside strict mode").withRank(KeyRanks.Invisible)
  private val bonsaiValidated =
    settingKey[Unit]("Reject ids no tool knows when the build loads").withRank(KeyRanks.Invisible)
  private val bonsaiStrictSummary =
    taskKey[Unit]("Log how many findings strict mode would have failed on").withRank(KeyRanks.Invisible)
  private val bonsaiStored =
    taskKey[Seq[StrictCount.Finding]]("The stored findings of files this run did not report").withRank(
      KeyRanks.Invisible
    )
  private val bonsaiPrintStored =
    taskKey[Unit]("Log the stored findings of files this run did not report").withRank(KeyRanks.Invisible)
  private val bonsaiWarnStale =
    taskKey[Unit]("Warn when .bonsai.conf changed after the build loaded it").withRank(KeyRanks.Invisible)
  private val bonsaiModeId =
    settingKey[String]("The bonsaiMode option value the tools read").withRank(KeyRanks.Invisible)
  private val bonsaiEnabled =
    settingKey[Boolean]("Whether bonsai analyses this project").withRank(KeyRanks.Invisible)
  private val bonsaiConfiguration =
    settingKey[BonsaiConfiguration.Configuration]("The settings .bonsai.conf gives").withRank(KeyRanks.Invisible)

  // The kinds of effects a policy may allow.
  private val Effects = Set("reads", "writes", "input", "output", "random", "unknown")

  private def modeId(mode: BonsaiMode): String = mode.toString.toLowerCase(java.util.Locale.ROOT)

  private def modeOf(id: String): BonsaiMode = id match {
    case "strict" => BonsaiMode.Strict
    case "audit"  => BonsaiMode.Audit
    case _        => BonsaiMode.Relaxed
  }

  private def title(mode: String): String = mode match {
    case "relaxed" => "Relaxed"
    case "strict"  => "Strict"
    case "audit"   => "Audit"
    case other     => other
  }

  override def globalSettings: Seq[Setting[?]] = Seq(
    bonsaiMode :=
      ModeResolution.fromEnvironment(
        sys.props.get("bonsai.mode"),
        sys.env.get("BONSAI_MODE"),
        sys.env.contains("CI")
      ).fold(sys.error, { case (id, _) => modeOf(id) }),
    commands += Command.args("bonsaiCheck", "[relaxed|strict|audit]") { (state, args) =>
      val extracted = Project.extract(state)
      val active    = modeId(extracted.get(extracted.currentRef / bonsaiMode))
      val steps     =
        List("bonsaiWarnStale", "Test/compile", "bonsaiPrintStored", "bonsaiScalafixCheck", "bonsaiAnalyse")
      def closing(mode: String) = if (mode == "relaxed") List("bonsaiStrictSummary") else Nil
      StrictCount.reset()
      args.toList match {
        case Nil =>
          ModeResolution.mismatch(active, sys.props.get("bonsai.mode")).foreach(Compat.fail)
          state.log.info(
            ModeResolution.describe(
              active,
              sys.props.get("bonsai.mode"),
              sys.env.get("BONSAI_MODE"),
              sys.env.contains("CI")
            )
          )
          (steps ::: closing(active)) ::: state
        case List(raw) =>
          val requested = ModeResolution.parse(raw, "bonsaiCheck").fold(Compat.fail, identity)
          if (requested != active) {
            state.log.info(s"bonsai: switching from $active mode to $requested mode")
            (s"set ThisBuild / bonsaiMode := BonsaiMode.${title(requested)}" :: steps :::
              closing(requested)) ::: state
          } else {
            state.log.info(s"bonsai: $active mode")
            (steps ::: closing(active)) ::: state
          }
        case _ =>
          Compat.fail("bonsaiCheck takes at most one mode argument: relaxed, strict, or audit")
      }
    }
  )

  // Defaults live in ThisBuild so one assignment there configures every project, and a project can still override.
  override def buildSettings: Seq[Setting[?]] = Seq(
    Compat.capture(StrictCount.appenders),
    scalafixCallback    := StrictCount.callback((Global / scalafixCallback).value),
    bonsaiConfiguration := BonsaiConfiguration.read(baseDirectory.value / BonsaiConfiguration.FileName),
    bonsaiDisabled      := bonsaiConfiguration.value.build.disabled.getOrElse(Set.empty),
    bonsaiEnabledRules  := bonsaiConfiguration.value.build.enabled.getOrElse(Set.empty),
    bonsaiErrors        := bonsaiConfiguration.value.build.errors.getOrElse(Set.empty),
    bonsaiNonfatal      := bonsaiConfiguration.value.build.nonfatal.getOrElse(Set.empty),
    bonsaiWildcards     := bonsaiConfiguration.value.build.wildcards.getOrElse(2),
    bonsaiOptionFold    := bonsaiConfiguration.value.build.optionFold.getOrElse(BonsaiConfiguration.OptionFolds.head),
    bonsaiBaseline      :=
      IO.resolve(
        baseDirectory.value,
        file(bonsaiConfiguration.value.baseline.getOrElse(BonsaiConfiguration.DefaultBaseline))
      ),
    bonsaiPurity :=
      IO.resolve(
        baseDirectory.value,
        file(bonsaiConfiguration.value.purity.getOrElse(BonsaiConfiguration.DefaultPurity))
      ),
    bonsaiEffects           := bonsaiConfiguration.value.effects.getOrElse(Map.empty),
    bonsaiConcurrent        := bonsaiConfiguration.value.concurrent.getOrElse(Set.empty),
    bonsaiGenerated         := bonsaiConfiguration.value.generated.getOrElse(Set.empty),
    bonsaiGeneratedDisabled := bonsaiConfiguration.value.disabledOverGenerated,
    bonsaiHot               := bonsaiConfiguration.value.hot.getOrElse(Set.empty),
    bonsaiReflective        := bonsaiConfiguration.value.reflective.getOrElse(Set.empty),
    bonsaiIntended          := bonsaiConfiguration.value.intended.getOrElse(Set.empty),
    bonsaiTiers             := bonsaiConfiguration.value.tiers.getOrElse(Set.empty),
    bonsaiChecked           := bonsaiConfiguration.value.checked.getOrElse(Set.empty),
    bonsaiBounded           := bonsaiConfiguration.value.bounded.map(bound => (bound.member, bound.max, bound.reason)),
    bonsaiNesting           := bonsaiConfiguration.value.nesting,
    // The JVM would otherwise take a quarter of the host's memory, which a shared machine runs out of.
    bonsaiAnalysisHeap     := "4g",
    bonsaiAnalysisJavaHome := ManifestLines.defaultJdk
  )

  override def projectSettings: Seq[Setting[?]] = Seq(Compile, Test).flatMap(inConfig(_)(configured)) ++ Seq(
    bonsaiEnabled      := !bonsaiConfiguration.value.excludedModules.contains(thisProject.value.id),
    bonsaiDisabled     := ownOr(bonsaiDisabled)(_.disabled).value,
    bonsaiEnabledRules := ownOr(bonsaiEnabledRules)(_.enabled).value,
    bonsaiErrors       := ownOr(bonsaiErrors)(_.errors).value,
    bonsaiNonfatal     := ownOr(bonsaiNonfatal)(_.nonfatal).value,
    bonsaiWildcards    := ownOr(bonsaiWildcards)(_.wildcards).value,
    bonsaiOptionFold   := ownOr(bonsaiOptionFold)(_.optionFold).value,
    bonsaiValidated    := {
      val unknown = (bonsaiDisabled.value ++ bonsaiEnabledRules.value ++ bonsaiErrors.value ++ bonsaiNonfatal.value) --
        (Checks ++ Findings ++ Rules ++ Bans)
      reject(unknown)(bad =>
        s"bonsai: unknown ids ${bad.toSeq.sorted.mkString(", ")}; the ids are the compiler plugin checks " +
          s"${Checks.toSeq.sorted.mkString(", ")}; the analysis rules ${Findings.toSeq.sorted.mkString(", ")}; " +
          s"and the scalafix rules ${(Rules ++ Bans).mkString(", ")}"
      )
      reject(bonsaiEnabledRules.value -- OptIn)(bad =>
        s"bonsai: only opt-in rules can be enabled, not ${bad.toSeq.sorted.mkString(", ")}; the opt-in rules " +
          s"are ${OptIn.toSeq.sorted.mkString(", ")}"
      )
      reject(bonsaiEffects.value.values.flatten.toSet -- Effects)(bad =>
        s"bonsai: unknown effect kinds ${bad.toSeq.sorted.mkString(", ")}; the kinds are " +
          Effects.toSeq.sorted.mkString(", ")
      )
      reject(bonsaiConfiguration.value.projects.keySet -- loadedBuild.value.allProjectRefs.map(_._1.project))(bad =>
        s"bonsai: .bonsai.conf configures projects ${bad.toSeq.sorted.mkString(", ")}, which the build does not have"
      )
      reject(bonsaiConfiguration.value.excludedModules -- loadedBuild.value.allProjectRefs.map(_._1.project))(bad =>
        s"bonsai: excluded-modules names modules the build does not have: ${bad.toSeq.sorted.mkString(", ")}"
      )
    },
    bonsaiModeId  := modeId(bonsaiMode.value),
    bonsaiJdk     := (Compile / javaHome).value.getOrElse(ManifestLines.defaultJdk),
    bonsaiLibrary := Compat.uncached(
      Library.detect(
        bonsaiConfiguration.value.library(thisProject.value.id),
        (publish / skip).value,
        licenses.value.nonEmpty || developers.value.nonEmpty || homepage.value.isDefined,
        (Compile / discoveredMainClasses).value
      )
    ),
    libraryDependencies ++= {
      if (isMetaBuild.value || !bonsaiEnabled.value) Nil
      else
        ScalaVersions.plugin(scalaVersion.value) match {
          case Some(line) =>
            Seq(compilerPlugin((Organization % "bonsai-plugin" % Version).cross(CrossVersion.constant(line))))
          case None =>
            sLog.value.warn(
              s"bonsai: no compiler plugin for Scala ${scalaVersion.value} in ${name.value}; " +
                s"its checks are skipped (built for $builtLines)"
            )
            Nil
        }
    },
    Compile / scalacOptions := {
      def option(name: String, ids: Set[String]) = (ids & Checks).toSeq.sorted.map(id => s"-P:bonsai:$name=$id")
      def skipped(ids: Set[String])              =
        if (ids.contains("*")) Seq("-P:bonsai:generated-disable=*") else option("generated-disable", ids)
      def escape(path: String) = path.replaceAll("""([*?\[\]{}\\])""", """\\$1""")
      val own                  = (Compile / scalacOptions).value
      val managedDirectories   = (Compile / managedSourceDirectories).value
      if (isMetaBuild.value || !bonsaiEnabled.value) own
      else {
        val plugin =
          if (ScalaVersions.plugin(scalaVersion.value).isEmpty) Nil
          else
            (s"-P:bonsai:mode=${bonsaiModeId.value}" +:
              (option("disable", bonsaiDisabled.value) ++ option("error", bonsaiErrors.value) ++
                option("warn", bonsaiNonfatal.value) :+ s"-P:bonsai:wildcards=${bonsaiWildcards.value}")) ++
              Seq(s"-P:bonsai:option-fold=${bonsaiOptionFold.value}") ++
              bonsaiHot.value.toSeq.sorted.map(glob => s"-P:bonsai:hot=$glob") ++
              bonsaiBounded.value.map { case (member, max, _) => s"-P:bonsai:bounded=$member:$max" } ++
              bonsaiChecked.value.toSeq.sorted.map(tpe => s"-P:bonsai:checked=$tpe") ++
              bonsaiGenerated.value.toSeq.sorted.map(glob => s"-P:bonsai:generated=$glob") ++
              managedDirectories.map(dir => s"-P:bonsai:generated=${escape(dir.toString)}/**") ++
              skipped(bonsaiGeneratedDisabled.value)
        own ++ plugin
      }
    },
    semanticdbEnabled := !isMetaBuild.value,
    scalafixCaching   := isMetaBuild.value,
    // The rules are a Scala 3 artifact, while sbt-scalafix resolves %% rules against Scala 2.13.
    scalafixDependencies ++= (if (isMetaBuild.value) Nil else Seq(Organization % "bonsai-scalafix_3" % Version)),
    // scalafixConfig is a setting, so the file it names is written by a task each scalafix run depends on.
    scalafixConfig       := Some(target.value / "bonsai" / "scalafix.conf"),
    bonsaiScalafixConfig := Compat.uncached(scalafixConfiguration(
      target.value / "bonsai" / "scalafix.conf",
      (ThisBuild / baseDirectory).value / ".scalafix.conf",
      if (bonsaiEnabled.value)
        Rules.filter(rule => !OptIn(rule) || bonsaiEnabledRules.value(rule)).filterNot(bonsaiDisabled.value)
          .filter(supported(_, scalaVersion.value))
      else Seq("DisableSyntax"),
      if (bonsaiMode.value != BonsaiMode.Strict) (Rules ++ Bans).flatMap(id => BanLints.getOrElse(id, Seq(id)))
      else keptLints(bonsaiNonfatal.value),
      banSettings(bonsaiDisabled.value)
    )),
    Compile / scalafix / unmanagedSources :=
      (if (bonsaiEnabled.value) (Compile / scalafix / unmanagedSources).value else Nil),
    Test / scalafix / unmanagedSources :=
      (if (bonsaiEnabled.value) (Test / scalafix / unmanagedSources).value else Nil),
    Compile / scalafix := (Compile / scalafix).dependsOn(bonsaiScalafixConfig).evaluated,
    Test / scalafix    := (Test / scalafix).dependsOn(bonsaiScalafixConfig).evaluated,
    scalafixAll        := scalafixAll.dependsOn(bonsaiScalafixConfig).evaluated,
    bonsaiPrepared     := Compat.uncached(prepare.value),
    bonsaiManifest     := Compat.uncached {
      bonsaiPrepared.value.fold(target.value / "bonsai" / "manifest.tsv")(_.manifest)
    },
    bonsaiManifest / aggregate    := false,
    bonsaiAnalyse                 := Compat.uncached(analyseChecked(Nil).value),
    bonsaiAnalyse / aggregate     := false,
    bonsaiAnalyseInfo             := Compat.uncached(analyseChecked(Seq("--info")).value),
    bonsaiAnalyseInfo / aggregate := false,
    bonsaiScalafixCheck           := Compat.uncached {
      scalafixAll.toTask(" --check").result.value.toEither match {
        case Right(_)                                         => ()
        case Left(_) if bonsaiMode.value != BonsaiMode.Strict =>
          streams.value.log.warn(s"scalafix --check failed; continuing in ${bonsaiModeId.value} mode")
        case Left(incomplete) => throw incomplete
      }
    },
    bonsaiStrictCounts               := Compat.uncached(strictCounts.value.toMap),
    bonsaiStrictCounts / aggregate   := false,
    bonsaiStrictSummary              := Compat.uncached(streams.value.log.info(StrictCount.line(strictCounts.value))),
    bonsaiStrictSummary / aggregate  := false,
    bonsaiStoredFindings             := Compat.uncached(bonsaiStored.value.map(StrictCount.render)),
    bonsaiStoredFindings / aggregate := false,
    bonsaiStored                     := Compat.uncached(storedFindings.value),
    bonsaiStored / aggregate         := false,
    bonsaiPrintStored                := Compat.uncached {
      val logger = streams.value.log
      bonsaiStored.value.foreach(finding =>
        logger.log(StrictCount.level(finding.severity), StrictCount.render(finding))
      )
    },
    bonsaiPrintStored / aggregate := false,
    bonsaiWarnStale               := Compat.uncached {
      val logger = streams.value.log
      val file   = (ThisBuild / baseDirectory).value / BonsaiConfiguration.FileName
      BonsaiConfiguration.stale(file, bonsaiConfiguration.value).foreach(logger.warn(_))
    },
    bonsaiWarnStale / aggregate := false,
    bonsaiBaselineWrite         := Compat.uncached {
      val _ = analyse((baseline, _) => Seq("--write-baseline", baseline.getAbsolutePath)).value
      bonsaiBaseline.value
    },
    bonsaiBaselineWrite / aggregate := false,
    bonsaiPurityWrite               := Compat.uncached {
      val _ = analyse((_, purity) => Seq("--write-purity-lock", purity.getAbsolutePath)).value
      bonsaiPurity.value
    },
    bonsaiPurityWrite / aggregate := false
  )

  // the scalafix lints a build keeps as warnings in the strict mode
  private def keptLints(nonfatal: Set[String]): Seq[String] = (Rules ++ Bans).filter(nonfatal).flatMap(id =>
    BanLints.getOrElse(id, Seq(id))
  )

  private def compiledPaths: Def.Initialize[Task[(Seq[String], Seq[String])]] = Def.task {
    val converter = fileConverter.value
    val relations = compile.value.asInstanceOf[Analysis].relations
    (
      relations.allSources.toSeq.map(entry => converter.toPath(entry).toString).sorted,
      relations.allProducts.toSeq.map(entry => converter.toPath(entry).toString).sorted
    )
  }

  // The problems the compiler reported for this configuration, which it keeps in the analysis.
  private def problems: Def.Initialize[Task[Seq[Problem]]] = Def.task {
    compile.value.asInstanceOf[Analysis].infos.allInfos.values.toSeq.flatMap(_.getReportedProblems.toSeq)
  }

  private def compilerFindings: Def.Initialize[Task[Seq[StrictCount.Finding]]] = Def.task {
    StrictCount.compiler(problems.value.map(StrictCount.of), BonsaiArtifacts.fatalChecks, bonsaiNonfatal.value)
  }

  // Aggregated projects bonsai does not run on, such as native toolchain builds, lack the JVM settings it reads.
  private def enabledProjects: Def.Initialize[Task[Seq[ProjectRef]]] = Def.task {
    val data = buildStructure.value.data
    thisProjectRef.all(ScopeFilter(inAggregates(ThisProject))).value
      .filter(ref => (ref / bonsaiEnabled).get(data).contains(true))
  }

  // Aggregated projects share the logs of scalafix and the analysis, so the lints kept as warnings are those of any.
  private def strictCounts: Def.Initialize[Task[StrictCount.Counts]] = Def.taskDyn {
    val compiled = ScopeFilter(inProjects(enabledProjects.value*), inConfigurations(Compile, Test))
    Def.task {
      val nonfatal  = bonsaiNonfatal.all(ScopeFilter(inAggregates(ThisProject))).value.flatten.toSet
      val compilers = compilerFindings.all(compiled).value.flatten
      val fixes     = StrictCount.scalafix(StrictCount.scalafixOutput(), keptLints(nonfatal).toSet)
      StrictCount.counts(compilers, fixes, StrictCount.analysis(StrictCount.analysisOutput()))
    }
  }

  // The findings of files the compiler of this run did not print, which an incremental build leaves in the analysis.
  private def storedFindings: Def.Initialize[Task[Seq[StrictCount.Finding]]] = Def.taskDyn {
    val compiled = ScopeFilter(inProjects(enabledProjects.value*), inConfigurations(Compile, Test))
    Def.task {
      val stored = StrictCount.bonsai(problems.all(compiled).value.flatten)
      StrictCount.unreported(stored, StrictCount.compiledFiles())
    }
  }

  // judged on the options the compile itself gets, to which the build can still add after these settings
  private def compiled: Setting[?] = compile / scalacOptions := {
    val own = (compile / scalacOptions).value
    if (isMetaBuild.value || !bonsaiEnabled.value) own
    else {
      val routed = CompilerOptions.routed(own, bonsaiModeId.value == "strict", bonsaiNonfatal.value, scalaVersion.value)
      val unused = CompilerOptions.unused(own, bonsaiDisabled.value, scalaVersion.value)
      routed ++ own ++ unused
    }
  }

  private def unchanged: Setting[?] = incOptions := Compat.uncached {
    val options = incOptions.value
    options.withIgnoredScalacOptions(options.ignoredScalacOptions() :+ Pattern.quote(CompilerOptions.Demotion))
  }

  private def configured: Seq[Setting[?]] = Seq(compiled, unchanged, progressed)

  private def progressed: Setting[?] =
    compileProgress := Compat.uncached(StrictCount.progress(compileProgress.value))

  private def supported(rule: String, scala: String): Boolean = rule match {
    case "RemoveUnused"        => ScalaVersions.removeUnusedRule(scala, _root_.scalafix.sbt.BuildInfo.scalafixVersion)
    case "ExplicitResultTypes" => ScalaVersions.explicitResultTypes(scala)
    case _                     => true
  }

  // The lines the compiler plugin is built for, with the oldest patch of those it does not run in from the first.
  private def builtLines: String =
    BonsaiArtifacts.lines.map(line => BonsaiArtifacts.oldest.get(line).fold(line)(oldest => s"$line from $oldest"))
      .mkString(", ")

  private def own(
      configured: BonsaiConfiguration.Configuration,
      project: String
  ): Option[BonsaiConfiguration.Settings] =
    configured.projects.get(project)

  private def ownOr[A](key: SettingKey[A])(pick: BonsaiConfiguration.Settings => Option[A]): Def.Initialize[A] =
    Def.setting {
      own(bonsaiConfiguration.value, thisProject.value.id).flatMap(pick).getOrElse((ThisBuild / key).value)
    }

  private def extendsTest(configuration: sbt.librarymanagement.Configuration): Boolean =
    configuration.extendsConfigs.exists(parent => parent.name == Test.name || extendsTest(parent))

  private case class Analysed(
      project: String,
      configuration: String,
      scope: String,
      classes: String,
      library: Boolean,
      required: Seq[String],
      sources: Seq[String],
      products: Seq[String],
      classpath: Seq[String],
      managed: Seq[String],
      managedDirectories: Seq[String],
      resources: Seq[String]
  )

  private case class Prepared(
      manifest: File,
      versions: Seq[String],
      resolution: DependencyResolution,
      directory: File,
      log: Logger
  )

  // A configuration with nothing to compile, or whose classes or sources another one of its project already holds,
  // as one that shares its parent's settings does, adds nothing to analyse.
  private def redundant(entries: Seq[Analysed]): Seq[Analysed] =
    entries.groupBy(_.project).values.toSeq.flatMap { own =>
      def base(entry: Analysed) = entry.configuration == Compile.name || entry.configuration == Test.name
      val (primary, extra)      = own.partition(base(_))
      extra.sortBy(_.configuration).foldLeft((primary, Vector.empty[Analysed])) { case ((kept, dropped), entry) =>
        if (
          entry.sources.isEmpty ||
          kept.exists(other => other.classes == entry.classes || other.sources.toSet == entry.sources.toSet)
        ) (kept, dropped :+ entry)
        else (kept :+ entry, dropped)
      }._2
    }

  // The settings of the bans that are on and off, a ban being off when any of its lints is disabled.
  private def banSettings(disabled: Set[String]): (Seq[String], Seq[String]) = {
    val bans      = if (disabled("DisableSyntax")) Nil else BanTable
    val (off, on) = bans.partition { case (_, lints) => lints.exists(disabled) }
    (on.map(_._1), off.map(_._1))
  }

  // Scalafix refuses to organise the imports of a configuration that has RemoveUnused remove them, as it does unless
  // told otherwise once any of its settings is given.
  private def importSettings(user: File): Seq[String] = {
    val config    = ConfigFactory.parseFile(user).resolve()
    val organised = config.hasPath("rules") &&
      (config.getValue("rules").unwrapped match {
        case rules: java.util.List[?] => rules.contains("OrganizeImports")
        case rule                     => rule == "OrganizeImports"
      })
    if (organised) Seq("RemoveUnused.imports = false") else Nil
  }

  // The user's own file supplies rule settings and any rules of its own, which bonsai's rules extend; it can turn
  // a ban off, while a disabled ban stays off.
  private def scalafixConfiguration(
      file: File,
      user: File,
      rules: Seq[String],
      nonfatal: Seq[String],
      bans: (Seq[String], Seq[String])
  ): File = {
    val include = if (user.exists) "include file(\"" + user.getAbsolutePath + "\")\n" else ""
    def list(key: String, values: Seq[String]) =
      values.map(value => "  \"" + value + "\"").mkString(s"$key = $${?$key} [\n", "\n", "\n]\n")
    val (enabled, disabled) = bans
    IO.write(
      file,
      (enabled.map(ban => s"$ban = true") ++ Settings ++ importSettings(user)).map(_ + "\n").mkString + include +
        disabled.map(ban => s"$ban = false\n").mkString +
        list("rules", rules) + list("lint.warning", nonfatal)
    )
    file
  }

  // Compiles what the analysis reads and writes its manifest, or prepares nothing when no project is analysed.
  private def prepare: Def.Initialize[Task[Option[Prepared]]] = Def.taskDyn {
    val data       = buildStructure.value.data
    val candidates = enabledProjects.value
    // The TASTy the analysis reads is Scala 3's, so Scala 2 projects, and cross-built ones while they build with
    // Scala 2, are left out.
    def version(ref: ProjectRef) = (ref / scalaVersion).get(data).getOrElse("")
    val (legacy, enabled)        = candidates.partition(ref => ScalaVersions.scala2(version(ref)))
    val skipped                  = ScalaVersions.skipped(legacy.map(ref => ref.project -> version(ref)))
    // Scala Native and Scala.js twins compile the JVM project's sources again, so the JVM copy stands for those, and
    // the analysis reads only the classes of their own sources.
    def twin(ref: ProjectRef) = (ref / thisProject).get(data).exists(_.autoPlugins.exists(plugin =>
      plugin.label.endsWith("ScalaNativePlugin") || plugin.label.endsWith("ScalaJSPlugin")
    ))
    val (twins, jvm) = enabled.partition(twin(_))
    val platforms    = if (jvm.nonEmpty) twins.map(_.project).toSet else Set.empty[String]
    // Configurations that extend Test, as integration tests do, hold test code too.
    val tests = enabled.view.flatMap(ref => (ref / thisProject).get(data).toList.flatMap(_.configurations))
      .filter(extendsTest(_)).toSeq.groupBy(_.name).values.map(_.head).toSeq.sortBy(_.name)
    val testNames      = tests.map(_.name).toSet + Test.name
    val configurations = Compile +: Test +: tests
    val analysed       = ScopeFilter(inProjects(enabled*), inConfigurations(configurations*))
    val fixtures       = Fixtures.fixtures(buildStructure.value)
    if (enabled.isEmpty)
      Def.task {
        skipped.foreach(streams.value.log.info(_))
        IO.delete(target.value / "bonsai" / "manifest.tsv")
        None
      }
    else Def.task {
      skipped.foreach(streams.value.log.info(_))
      val entries = Def.task {
        val (compiled, products) = compiledPaths.value
        val _                    = resources.value
        val id                   = thisProject.value.id
        val name                 = configuration.value.name
        val scope                = ManifestLines.scope(fixtures, id, testNames(name))
        Analysed(
          id,
          name,
          scope,
          classDirectory.value.toString,
          bonsaiLibrary.value,
          Classpaths.interSort(thisProjectRef.value, configuration.value, settingsData.value, buildDependencies.value)
            .map(_._1.project),
          compiled,
          products,
          Compat.dependencyPaths.value,
          managedSources.value.map(_.toString),
          managedSourceDirectories.value.map(_.toString),
          ManifestLines.resources(resources.value.map(_.toString), resourceDirectories.value.map(_.toString))
        )
      }.all(analysed).value
      val kept    = entries.filterNot(redundant(entries).toSet)
      val outputs = kept.flatMap(entry =>
        ManifestLines.outputs(entry.project, entry.scope, entry.library, entry.classes)
      )
      val analysedOutputs = kept.map(_.classes).toSet
      val depends   = ManifestLines.depends(kept.map(entry => ManifestLines.Requirement(entry.project, entry.required)))
      val libraries = kept.groupBy(entry => entry.project -> entry.scope).toSeq.sortBy(_._1).map {
        case ((id, scope), group) =>
          val jars = group.flatMap(_.classpath).distinct.filterNot(analysedOutputs)
          (id, scope, jars, jars.collect { case Javalib(version) => version })
      }
      val log = streams.value.log
      // a Scala 2 project excludes the Scala 3 library, which the analysis needs, and the pins, exclusions and conflict
      // rules of any project would change the libraries it runs on
      val resolution = CoursierDependencyResolution(
        Def.task(csrConfiguration.value).all(analysed).value.head.withForceVersions(Vector.empty)
          .withExcludeDependencies(Vector.empty).withReconciliation(Vector.empty)
      )
      val directory  = target.value
      val interfaces = libraries.flatMap(_._4).distinct.map { version =>
        version -> javalibInterface(version, resolution, directory, log)
      }.toMap
      val classpath = libraries.flatMap { case (id, scope, jars, versions) =>
        ManifestLines.classpath(
          id,
          scope,
          jars ++ versions.headOption.map(interfaces).getOrElse(Vector.empty)
        )
      }
      val platform        = ManifestLines.platforms(platforms)
      val compilerOptions = Def.task {
        val id    = thisProject.value.id
        val flags = (compile / scalacOptions).value
        if (fixtures(id)) Nil
        else
          ManifestLines.options(id, flags) ++
            ManifestLines.recorded(
              id,
              bonsaiModeId.value == "audit" && ScalaVersions.plugin(scalaVersion.value).isDefined
            )
      }.all(ScopeFilter(inProjects((if (jvm.nonEmpty) jvm else enabled)*), inConfigurations(Compile))).value.flatten
      // Every platform's sources, so copies between the directories of a cross-built project show.
      val sources   = kept.flatMap(entry => ManifestLines.sources(entry.project, entry.scope, entry.sources))
      val products  = kept.flatMap(entry => ManifestLines.products(entry.project, entry.scope, entry.products))
      val resourced = entries.flatMap(_.resources).distinct ++ ManifestLines.resourced(entries.map(_.project))
      val generated =
        ManifestLines.generated(kept.flatMap(_.managedDirectories).distinct, kept.flatMap(_.managed).distinct)
      val jdk      = ManifestLines.jdk(bonsaiJdk.value)
      val manifest = directory / "bonsai" / "manifest.tsv"
      val text     = bonsaiConfiguration.value.text
      IO.write(
        manifest,
        ManifestLines.render(
          outputs ++ platform ++ jdk ++ classpath ++ depends ++ compilerOptions ++ sources ++ products ++ resourced ++
            generated ++
            text,
          (ThisBuild / baseDirectory).value
        )
      )
      val versions = Def.task(scalaVersion.value).all(analysed).value.distinct
      Some(Prepared(manifest, versions, resolution, directory, log))
    }
  }

  private def analyseChecked(extra: Seq[String]): Def.Initialize[Task[Unit]] = Def.taskDyn {
    val _ = bonsaiWarnStale.value
    Def.task {
      ModeResolution.mismatch(bonsaiModeId.value, sys.props.get("bonsai.mode")).foreach(Compat.fail)
      val code = analyse((_, _) => extra).value
      if (code != 0) Compat.fail("bonsai analysis failed")
    }
  }

  private def reject(bad: Set[String])(message: Set[String] => String): Unit =
    if (bad.nonEmpty) Compat.fail(message(bad))

  // Runs the analysis with `extra` arguments derived from the baseline and purity files, returning its exit code.
  private def analyse(extra: (File, File) => Seq[String]): Def.Initialize[Task[Int]] = Def.taskDyn {
    val analysisJdk = AnalysisJdk.select(bonsaiAnalysisJavaHome.value, AnalysisJdk.probe).fold(Compat.fail, identity)
    Def.task {
      val baseline = bonsaiBaseline.value
      val purity   = bonsaiPurity.value
      val threads  = Parallelism.of(concurrentRestrictions.value)
      val options  = Seq("--mode", bonsaiModeId.value, "--parallelism", threads.toString) ++
        BonsaiConfiguration.Analysis(
          bonsaiDisabled.value,
          bonsaiErrors.value,
          bonsaiNonfatal.value,
          bonsaiEffects.value,
          bonsaiConcurrent.value,
          bonsaiGenerated.value,
          bonsaiGeneratedDisabled.value,
          bonsaiReflective.value,
          bonsaiHot.value,
          bonsaiIntended.value,
          bonsaiTiers.value,
          bonsaiBounded.value.map { case (member, max, reason) => BonsaiConfiguration.Bound(member, max, reason) },
          bonsaiNesting.value
        ).options(Findings, baseline, purity) ++
        extra(baseline, purity)
      val heap = bonsaiAnalysisHeap.value
      StrictCount.resetAnalysis()
      bonsaiPrepared.value match {
        case None           => 0
        case Some(prepared) =>
          val tool = analysisClasspath(prepared.resolution, prepared.versions, prepared.directory, prepared.log)
          Fork.java(
            ForkOptions().withJavaHome(analysisJdk).withRunJVMOptions(Vector(s"-Xmx$heap"))
              .withOutputStrategy(OutputStrategy.LoggedOutput(StrictCount.analysisLogger)),
            Seq(
              "-cp",
              tool.mkString(java.io.File.pathSeparator),
              "net.kurobako.bonsai.analysis.CLI",
              "--manifest",
              prepared.manifest.getAbsolutePath
            ) ++ options
          )
      }
    }
  }

  private val Javalib = ".*/javalib_native[^/]*/([^/]+)/.*".r

  // Scala Native's javalib ships its interface to the runtime as NIR only, which inline expansions in a twin's classes
  // reference, so the analysis reads the published class files of the same version.
  private def javalibInterface(
      version: String,
      resolution: DependencyResolution,
      target: File,
      log: Logger
  ): Vector[String] = {
    val module = ("org.scala-native" % "javalib-intf" % version).intransitive()
    resolution.retrieve(module, None, target / "bonsai" / "javalib-intf", log) match {
      case Right(files)  => files.toVector.map(_.toString)
      case Left(warning) =>
        log.warn(s"bonsai: cannot resolve javalib-intf $version: ${warning.resolveException.getMessage}")
        Vector.empty
    }
  }

  private def analysisClasspath(
      resolution: DependencyResolution,
      scalaVersions: Seq[String],
      target: File,
      log: Logger
  ): Vector[File] = {
    scalaVersions.find(!ScalaVersions.readable(_)).foreach(scalaVersion =>
      Compat.fail(
        s"bonsai: no analysis for Scala $scalaVersion (it reads the TASTy of Scala ${BonsaiArtifacts.analysisScala} " +
          "and the minor lines before it)"
      )
    )
    val module = Organization % "bonsai-analysis_3" % Version
    resolution.retrieve(module, None, target / "bonsai" / "analysis", log) match {
      case Right(files)  => files.toVector
      case Left(warning) =>
        Compat.fail(s"bonsai: cannot resolve the analysis: ${warning.resolveException.getMessage}")
    }
  }
}
