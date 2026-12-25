package net.kurobako.bonsai.analysis

import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.Compiler
import dotty.tools.dotc.Driver
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Contexts.ctx
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.tasty.TastyUnpickler
import dotty.tools.dotc.fromtasty.ReadTasty
import dotty.tools.dotc.fromtasty.TASTYCompiler
import dotty.tools.dotc.reporting.StoreReporter
import java.io.File
import java.nio.file.Files
import java.nio.file.Path
import net.kurobako.bonsai.java.{Model => JavaModel}
import net.kurobako.bonsai.lifting.{Purity as _, *}
import scala.annotation.tailrec
import scala.concurrent.Promise
import scala.util.Try
import scala.util.Using
import scala.util.control.NonFatal

/** Builds the reference graph and algebraic model of a whole build from the TASTy in its outputs. */
object Extraction {

  private def unresolved(names: Set[String]): Vector[String] = names.toVector.sorted.map(name =>
    s"$name is a class and a package on the classpath, which the compiler cannot read together"
  )

  /** The extracted model, with classes that could not be read or analysed listed as problems, and what the classpath
    * lacks as notes; `hot` holds the nodes of the classes the build marks hot, when it marks any.
    */
  case class Result(
      graph: Graph,
      algebra: Algebra.Model,
      smells: Smells.Model,
      designs: Designs.Model,
      structures: Structures.Model,
      equality: Equality.Model,
      members: Members.Model,
      clones: Vector[Clones.Group],
      bytecode: Vector[Bytecode.Method],
      complexities: Vector[Complexity.Summary],
      unusedBounds: Vector[Complexity.Bounded],
      pipelines: Vector[Pipelines.Lifted],
      megamorphic: Vector[Megamorphic.Found],
      shared: Vector[Megamorphic.Shared],
      hot: Option[Set[String]],
      purity: Purity.Model,
      lints: Vector[JavaLints.Found],
      problems: Vector[String],
      nesting: Nesting.Model = Nesting.Model.empty,
      reach: Reach = Reach.empty,
      notes: Vector[String] = Vector.empty,
      dictionaries: Vector[Dictionaries.Parameter] = Vector.empty,
      status: Vector[String] = Vector.empty,
      affixes: Affixes.Model = Affixes.Model.empty,
      caseParameters: CaseParameters.Model = CaseParameters.Model.empty,
      tuples: Tuples.Model = Tuples.Model.empty,
      timeUnits: TimeUnits.Model = TimeUnits.Model.empty,
      typeTests: TypeTests.Model = TypeTests.Model.empty,
      repetitions: Repetitions.Model = Repetitions.Model.empty,
      restricted: PackagePrivate.Model = PackagePrivate.Model.empty,
      orphans: Vector[OrphanGivens.Instance] = Vector.empty,
      instants: Instants.Model = Instants.Model.empty
  )

  private[analysis] case class Settings(
      generated: Vector[String],
      concurrent: Set[String],
      reflective: Vector[String],
      hot: Vector[String],
      bounded: Vector[Complexity.Bounded],
      parallel: Parallel
  )

  // The TASTy unpickler recurses over long import selector lists and deep trees.
  private val StackSize = 1L << 30

  // The compiler abandons recursion deeper than its fuel, which a chain of hundreds of calls exceeds.
  private val MaxFuel = 100000

  /** Extracts the build `manifest` describes; `concurrent` names methods that run the functions passed to them on other
    * threads, beside the standard ones, `reflective` globs the types the build names only in strings, and `hot` the
    * classes whose code runs hot, with `!` before a glob leaving out what it matches, and `bounded` the members and
    * parameters whose collections hold a declared number of elements; `facts` hold the bounds of methods the build
    * holds no code of. The stages that read files and touch no compiler state run on `parallel`.
    */
  def read(
      manifest: Manifest,
      generated: Vector[String] = Vector.empty,
      concurrent: Set[String] = Set.empty,
      reflective: Vector[String] = Vector.empty,
      hot: Vector[String] = Vector.empty,
      bounded: Vector[Complexity.Bounded] = Vector.empty,
      parallel: Parallel = Parallel.sequential
  ): Either[Vector[String], Result] =
    readDivided(manifest, Settings(generated, concurrent, reflective, hot, bounded, parallel), Clashes.runs(_, _, _))

  private[analysis] def readDivided(
      manifest: Manifest,
      settings: Settings,
      division: Clashes.Division,
      worlds: ClassSource => ClassWorld = source => ClassWorld(source.bytes(_))
  ): Either[Vector[String], Result] =
    Reach.source(manifest).fold(
      error => Left(Vector(error)),
      source =>
        Using.resource(source) { source =>
          val world  = worlds(source)
          val result = Promise[Either[Vector[String], Result]]()
          val thread = Thread(
            Thread.currentThread.getThreadGroup,
            () =>
              result.complete(
                Try(settled(manifest, settings, world, division))
              ): Unit,
            "bonsai-extraction",
            StackSize
          )
          thread.start()
          thread.join()
          result.future.value.fold[Either[Vector[String], Result]](Left(Vector("extraction terminated abnormally")))(
            _.fold(
              error => {
                error.printStackTrace()
                Left(Vector(s"extraction failed: $error"))
              },
              identity
            )
          )
        }
    )

  @tailrec private def settled(
      manifest: Manifest,
      settings: Settings,
      world: ClassWorld,
      division: Clashes.Division,
      known: Set[String] = Set.empty
  ): Either[Vector[String], Result] = {
    def clashing(read: Either[Vector[String], Result]) =
      Clashes.reported(read.fold(identity, result => result.problems ++ result.notes))
    val read     = Quiet.attempt(extract(manifest, settings, world, division, known))(clashing(_).diff(known).nonEmpty)
    val reported = clashing(read)
    if (reported.isEmpty) read
    else if (reported.subsetOf(known)) Left(unresolved(reported))
    else settled(manifest, settings, world, division, known ++ reported)
  }

  private def extract(
      manifest: Manifest,
      settings: Settings,
      world: ClassWorld,
      divide: Clashes.Division,
      known: Set[String]
  ): Either[Vector[String], Result] = {
    import settings.*
    // The compiler aborts the whole run on a file whose names or sections it cannot index, so those are set aside.
    // A platform twin compiles the shared sources again, so only the classes the JVM modules lack are its own. The
    // compiler finds every class through the directories of the files it reads, in their order, so the JVM modules'
    // come first and the shared classes resolve to their copies.
    val (twins, primary) = manifest.outputs.partition(output => manifest.platforms(output.module))
    val listed           = (primary ++ twins).map(output => output -> Outputs.files(output.path))
    val uncompiled       = lost(manifest, listed).groupBy(product => (product.module, product.scope)).toVector.map {
      case ((module, scope), missing) =>
        s"$module has ${scope.id} classes the compile recorded but the disk lacks, such as ${missing.head.path}; a " +
          "failed compile can leave them empty and a cached compile does not restore them, so run clean and compile again"
    }.sorted
    val shared = listed.collect {
      case (output, files) if !manifest.platforms(output.module) => files.map(output.path.relativize(_))
    }.flatten.toSet
    val classes        = listed.flatMap((output, files) => files.filter(_.toString.endsWith(".tasty")).map(output -> _))
    val (copies, kept) =
      classes.partition((output, file) => manifest.platforms(output.module) && shared(output.path.relativize(file)))
    val (own, jvm) = kept.partition((output, _) => manifest.platforms(output.module))
    val files      = kept.map(_._2)
    val checked    = files.zip(parallel.map(files)(file => Try(TastyUnpickler(Files.readAllBytes(file))).isSuccess))
    val readable   = checked.collect { case (file, true) => file }.toSet
    val tasty      = jvm.collect { case (_, file) if readable(file) => file }
    val division   = divide(manifest, listed, known)
    val apart      = division.fold(_ => Vector.empty, _.runs.drop(1))
    val separate   = apart.flatten.toSet
    val entries    = classesBy(listed, apart.nonEmpty)
    val together   = jvm.collect { case (output, file) if readable(file) && !separate(output) => file }
    val unreadable = checked.collect { case (file, false) => file }
    val skipped    =
      unreadable.map(file => s"class file ${file.getFileName.toString.stripSuffix(".tasty")} could not be read")
    val roots =
      (manifest.outputs.filterNot(output => manifest.resourced(output.module))
        .flatMap(output => Outputs.entryPoints(output.path)) ++ Outputs.entryPoints(manifest.resources)).toSet
    val matchers        = Texts.matchers(generated) :+ manifest.generatedMatcher
    val reflectiveGlobs = reflective.map(Globs.qualifiedNames(_))
    val java            = JavaConversion.collected(manifest, matchers, parallel, reflectiveGlobs)
    val moduleUses      = Modules.uses(manifest, java.nodes, java.reflections)
    val javaCosts       = JavaCosts(java.costs, Complexity.Declared(bounded))
    val clashes         = division.left.getOrElse(Vector.empty)
    val linker          = Reach.Linker(manifest, world)
    val status          = division.toOption.filter(_.runs.size > 1).map(divided =>
      s"read in ${divided.runs.size} groups: ${divided.because.mkString("; ")}"
    ).toVector
    if (uncompiled.nonEmpty) Left(uncompiled)
    else if (clashes.nonEmpty) Left(clashes)
    else if (tasty.isEmpty && (skipped ++ java.problems).nonEmpty) Left(skipped ++ java.problems)
    else if (tasty.isEmpty) {
      // A build of Java code alone has no TASTy to read, so the model the javac plugin collected is all of it.
      val graph                        = Graph(java.nodes, java.edges, roots ++ java.roots, java.bodies)
      val linked                       = linker.link(graph)
      val Reach.Reached(reach, unread) = Reach.of(linked, graph)
      Right(Result(
        graph,
        Algebra.Model(java.products, java.sums, java.guarded, java.preconditions, Vector.empty, Map.empty),
        Smells.Model(java.methods, java.sites, java.usages, Vector.empty, Vector.empty, Vector.empty, moduleUses),
        Designs.Model.empty,
        Structures.Model.empty,
        Equality.Model.empty,
        Members.Model.empty,
        java.clones,
        Vector.empty,
        javaCosts.summaries(linked.summaries.callee(_)),
        Vector.empty,
        Vector.empty,
        Vector.empty,
        Vector.empty,
        None,
        BytecodePurity.model(linked.summaries, java.nodes),
        java.lints,
        unread,
        reach = reach
      ))
    } else {
      // The class files are read beside the compiler, and joined where the result needs them.
      val bytecode = Bytecode.reading(primary.map(_.path), parallel)
      val lines    = Lines(manifest.relative(_))
      def collector(
          costs: Vector[JavaModel.Cost],
          entry: Set[Root],
          link: Option[Graph => Reach.Calls],
          foreign: Set[Output] = Set.empty,
          deferred: Boolean = false,
          keepCalls: Boolean = false
      ) =
        Collector(
          manifest.outputs,
          entries,
          manifest.libraries,
          matchers,
          concurrent,
          reflectiveGlobs,
          bounded,
          Globs.heat(hot),
          costs,
          References(_, _),
          lines,
          entry,
          link,
          foreign,
          deferred,
          keepCalls
        )
      val tastyPaths                                                              = relativePaths(manifest)
      def reading(phase: Collector, files: Vector[Path], classpath: Vector[Path]) = Reader(phase, tastyPaths).process(
        Array(
          "-from-tasty",
          "-Yretain-trees",
          "-Xmax-fuel",
          MaxFuel.toString,
          "-color:never",
          // Findings name types in one line each, which the printer would otherwise wrap.
          "-pagewidth",
          Int.MaxValue.toString,
          "-classpath",
          classpath.mkString(File.pathSeparator)
        ) ++ Option.when(Classpath.scalaJs(classpath))("-scalajs") ++ files.map(_.toString),
        StoreReporter()
      ).allErrors.map(_.message).distinct
      // The compiler resolves a class once per run, so the run reads the classpaths of the modules in turn, the JVM
      // modules' first, and a class several platforms' copies of a library hold resolves to the first copy.
      val readings                                              = Readings(manifest)
      val byPart                                                = manifest.outputs.groupBy(_.part)
      def outputsOf(parts: Vector[Output.Part])                 = parts.flatMap(byPart.getOrElse(_, Vector.empty))
      def behindOf(run: Set[Output], unbuilt: Set[Output.Part]) = {
        val beside =
          outputsOf(readings.required(run.map(_.part))).filterNot(output => manifest.platforms(output.module))
        (primary.filter(run) ++ beside).map(_.path).distinct ++ readings.of(run.map(_.part) ++ unbuilt)
      }
      val linking    = Some((graph: Graph) => linker.link(JavaConversion.merge(graph, java)))
      val everything = manifest.outputs.toSet
      val phase      = collector(java.costs, roots, linking, separate, apart.nonEmpty, keepCalls = true)
      val jvmModules = primary.map(_.module).toSet
      // A twin's classes resolve against its own and its peers' first, and the rest of its run behind them. The
      // copies are read for what they reference only, and the classes of its own sources are analysed as the JVM
      // modules' are.
      def twinning(run: Set[Output], target: Collector, behind: Vector[Path]): Vector[Twinned] = {
        val outputs = manifest.outputs.filter(run).groupMap(_.module)(_.path)
        val parts   = run.map(_.part).groupBy(_._1)
        Twins.reading(
          classes.filter((output, _) => !manifest.platforms(output.module) && run(output)),
          (copies ++ own.filter((_, file) => readable(file))).filter((output, _) => run(output)),
          shared
        ).map { twin =>
          val inRun = (twin.module +: Twins.peers(manifest, jvmModules, twin.module)).flatMap(outputs.getOrElse(
            _,
            Vector.empty
          ))
          val ahead = (inRun ++ outputsOf(readings.required(parts.getOrElse(twin.module, Set.empty))).map(_.path))
            .distinct
          val classpath    = readings.twin(twin.module, ahead, behind)
          val copies       = collector(Vector.empty, Set.empty, None)
          val own          = collector(Vector.empty, Set.empty, linking)
          val found        = reading(copies, twin.replaced, classpath) ++ reading(own, twin.own, classpath)
          val closedCopies = copies.outcome
          val closedOwn    = own.outcome
          target.absorb(closedCopies)
          target.absorb(closedOwn)
          Twinned(
            twin,
            closedOwn,
            closedCopies,
            closedCopies.problems ++ closedOwn.problems,
            found.toVector ++ closedCopies.notes ++ closedOwn.notes
          )
        }
      }
      val leading    = manifest.outputs.filterNot(separate).toSet
      val behind     = behindOf(leading, manifest.unbuilt)
      val phaseTwins = twinning(leading, phase, behind)
      val groupRuns  = apart.map { group =>
        val own    = collector(Vector.empty, Set.empty, linking, everything -- group, deferred = true)
        val inside = behindOf(group, Set.empty)
        val twins  = twinning(group, own, inside)
        val files  = jvm.collect { case (output, file) if group(output) && readable(file) => file }
        val found  = reading(own, files, inside)
        (own, twins, found)
      }
      val groups     = groupRuns.map(_._1)
      val groupTwins = groupRuns.flatMap(_._2)
      val twinRuns   = phaseTwins ++ groupTwins
      // A twin declares some of the types of the JVM modules again, and what the sources of its run record of them is
      // theirs.
      def standing(twins: Vector[Twinned]): String => Boolean = {
        val declared = twins.flatMap(_.reading.declared).toSet
        name => declared(name) || name.indices.exists(index => name(index) == '.' && declared(name.take(index)))
      }
      // A group reads a class again that an earlier run read from the same position, and what it records of that
      // class is the earlier run's.
      def copying(run: Collector.Outcome, before: Vector[Collector.Outcome]): String => Boolean =
        name => run.positionOf(name).exists(position => before.exists(_.positionOf(name).contains(position)))
      val errors                 = reading(phase, together, behind)
      def beside(run: Collector) = (phase +: groups).filterNot(_ eq run).foldLeft(Collector.Evidence.empty)(_ ++
        _.evidence(run))
      groups.foreach(run => run.conclude(beside(run)))
      val concluded = groups.map(_.outcome)
      concluded.foreach(phase.absorb(_))
      phase.conclude(beside(phase))
      val head  = phase.outcome
      val owned = phaseTwins.map(twin => Owned.Twin(twin.own, standing(phaseTwins))) ++
        concluded.zipWithIndex.map((group, index) =>
          Owned.Copy(group, copying(group, head +: concluded.take(index)))
        ) ++
        groupRuns.flatMap((_, twins, _) =>
          twins.map(twin => Owned.Twin(twin.own, standing(twins)))
        )
      val readers  = head +: (twinRuns.flatMap(twin => Vector(twin.own, twin.copies)) ++ concluded)
      val problems = skipped ++ java.problems ++ head.problems ++ twinRuns.flatMap(_.problems) ++
        concluded.flatMap(_.problems)
      val notes = head.notes ++ errors ++ twinRuns.flatMap(_.notes) ++
        groupRuns.zip(concluded).flatMap { case ((_, _, found), closed) => found ++ closed.notes }
      val graph   = JavaConversion.merge(head.graph, java)
      val asJvm   = jvmTwin(manifest)
      val orphans = OrphanGivens.movable(readers.flatMap(_.orphans).map(_.twinned(asJvm)), manifest)
      // A platform twin replaces some sources with its own of the same name, so the types in them cannot move.
      val twinned = manifest.sources.filter(source => manifest.platforms(source.module)).groupMap(_.module)(_.path)
        .values.map(paths => (paths.toSet, paths.map(_.getFileName).toSet)).toVector
      val replaced = manifest.sources.collect {
        case source
            if !manifest.platforms(source.module) &&
              twinned.exists((paths, names) => !paths(source.path) && names(source.path.getFileName)) =>
          source.path
      }
      // The classes of each twin's own sources are analysed apart from the JVM modules', and their models join.
      def joined[A](
          base: A,
          part: Collector.Outcome => A,
          join: (A, A) => A,
          excluding: (A, String => Boolean) => A = (model: A, _: String => Boolean) => model,
          excluded: Owned => Option[String => Boolean] = _.uses
      ): A =
        owned.foldLeft(base) { (all, run) =>
          join(
            all,
            excluded(run).fold(part(run.collector))(excluded => excluding(part(run.collector), excluded))
          )
        }
      val whole      = joined(head.structures, _.structures, _.joined(_), _.excluding(_), excluded = _.definitions)
      val structures = whole.copy(extents =
        whole.extents.filter((key, _) => graph.nodes.get(key).forall(node => !replaced.exists(_.endsWith(node.source))))
      )
      // The model of the Java code joins the model of the Scala code, so that the rules read both alike.
      val scala   = joined(head.algebra, _.algebra, _.joined(_), _.excluding(_), excluded = _.definitions)
      val algebra = scala.copy(
        products = scala.products ++ java.products,
        sums = scala.sums ++ java.sums,
        sites = scala.sites ++ java.guarded,
        preconditions = scala.preconditions ++ java.preconditions
      )
      // A source that a twin holds in a form of its own keeps its declarations where they stand, as the twin's cannot move along.
      val jvmPaths = manifest.sources.collect { case source if !manifest.platforms(source.module) => source.path }.toSet
      val seams    = manifest.sources.collect {
        case source if manifest.platforms(source.module) && !jvmPaths(source.path) => sourceSet(source.path.toString)
      }.toSet & jvmPaths.map(path => sourceSet(path.toString))
      def replacedAt(node: Node): Boolean = node.source.nonEmpty && seams(sourceSet(node.source))
      // Each run that reads a copy of a method counts the calls of every run, but its own type arguments alone.
      val analysed = owned.foldLeft(head.smells) { (all, run) =>
        val found = run.collector.smells
        all.joined(run match {
          case Owned.Twin(_, stands)  => found.excluding(stands)
          case Owned.Copy(_, repeats) => found.excluding(repeats).copy(instantiations = found.instantiations)
        })
      }
      val smells = analysed.copy(
        methods = analysed.methods ++ java.methods,
        instantiations = if (groups.isEmpty) analysed.instantiations else Smells.merged(analysed.instantiations),
        sites = analysed.sites ++ java.sites.map { case (name, sites) =>
          name -> (analysed.sites.getOrElse(name, Vector.empty) ++ sites)
        },
        usages = analysed.usages ++ java.usages,
        moduleUses = moduleUses,
        throwers = if (owned.isEmpty) analysed.throwers else Throwers.Model.empty
      )
      // A run of part of the build misses the uses and assignments in the rest of it, which the others record by name.
      def observed(part: Collector.Outcome) = {
        val others = readers.filterNot(_ eq part)
        part.memberships.observed(
          others.foldLeft(Map.empty[String, Set[Use]])((all, other) => Maps.join(all, other.usages)(_ ++ _)),
          others.flatMap(_.assignments).toSet,
          head.referrers
        )
      }
      val members = owned.foldLeft(observed(head))((all, run) =>
        all.joined(run.uses.fold(observed(run.collector))(excluded =>
          observed(run.collector).excluding(excluded)
        ))
      )
        .pinned(name => graph.nodes.get(name).exists(replacedAt(_)))
      val tested = members.members.collect {
        case member if member.users.exists(use => graph.nodes.get(use.node).isTest) => member.name
      }.toSet
      val isHot     = Globs.heat(hot)
      val unmatched = {
        val beside = (concluded ++ twinRuns.map(_.own)).map(_.unusedBounds.toSet)
        head.unusedBounds.filter(bound => beside.forall(_(bound)))
      }
      if (graph.nodes.isEmpty && problems.nonEmpty) Left(problems ++ notes)
      else {
        val linked                       = head.calls.getOrElse(linker.link(graph))
        val Reach.Reached(reach, unread) = Reach.of(linked, graph)
        val hotNames                     = graph.nodes.values.view.map(_.name).filter(isHot).toSet
        // Megamorphic calls cost only where the JVM compiles hot code, which a platform twin never runs on.
        val resolved = Megamorphic.resolve(
          (head +: concluded).flatMap(_.megamorphic).filter(site =>
            !(apart.nonEmpty && site.generic) &&
              graph.nodes.get(site.node).exists(node => !manifest.platforms(node.module) && hotNames(node.name))
          ),
          graph.nodes,
          linked.graph,
          world
        )
        Right(Result(
          graph,
          algebra,
          smells.tuned(tested),
          joined(head.designs, _.designs, _.joined(_), _.excluding(_), excluded = _.definitions),
          structures,
          joined(head.equality, _.equality, _.joined(_), _.excluding(_), excluded = _.definitions),
          members.copy(calls = java.callers),
          owned.foldLeft(head.duplicates)(_ ++ _.collector.duplicates) ++
            Clones.groups((head +: concluded).flatMap(_.candidates)) ++
            java.clones,
          bytecode(),
          joined[Vector[Complexity.Summary]](
            head.complexities,
            _.complexities,
            _ ++ _,
            (summaries, named) => summaries.filterNot(summary => named(summary.node)),
            excluded = _.definitions
          ),
          unmatched,
          owned.foldLeft(head.pipelines)(_ ++ _.collector.pipelines),
          resolved.filterNot(_.site.settled),
          Megamorphic.shared(resolved, graph.nodes, linked.graph, world),
          Option.when(hot.nonEmpty)(graph.nodes.keySet.filter(isHot)),
          joined(head.purity, _.purity, _.joined(_)),
          java.lints,
          problems ++ unread,
          joined(head.nesting(graph.rooted), _.nesting(graph.rooted), _.joined(_)).pinned(replacedAt(_)),
          reach,
          notes,
          owned.foldLeft(head.dictionaries)(_ ++ _.collector.dictionaries),
          status,
          joined(head.affixes, _.affixes, _.joined(_)),
          joined(head.caseParameters, _.caseParameters, _.joined(_)),
          joined(head.tuples, _.tuples, _.joined(_), _.excluding(_)),
          joined(head.timeUnits, _.timeUnits, _.joined(_)),
          joined(head.typeTests, _.typeTests, _.joined(_), _.excluding(_)),
          joined(head.repetitions, _.repetitions, _.joined(_)),
          readers.map(_.restricted).foldLeft(PackagePrivate.Model.empty)(_.joined(_))
            .twinned(asJvm).calledFromJava(java.callers, java.edges, java.bodies, graph.nodes),
          orphans,
          joined(head.instants, _.instants, _.joined(_))
        ))
      }
    }
  }

  private def jvmTwin(manifest: Manifest): String => String = {
    val (twins, jvm) = manifest.sources.partition(source => manifest.platforms(source.module))
    val owners       = jvm.map(source => source.path -> source.module).toMap
    val shared       = twins.flatMap(source => owners.get(source.path).map(source.module -> _)).toMap
    module => shared.getOrElse(module, module)
  }

  // The products the compiles recorded that the disk lacks and the read needs: those a class left on the disk refers
  // to, and all of a compile that kept none, as a build may delete classes it compiles and refers to nowhere.
  private def lost(manifest: Manifest, listed: Vector[(Output, Vector[Path])]): Vector[Output] = {
    val missing = manifest.products.filterNot(product => Files.exists(product.path))
    if (missing.isEmpty) missing
    else {
      val absent  = missing.toSet
      val emptied = manifest.products.groupBy(_.part).collect {
        case (part, products) if products.forall(absent) => part
      }.toSet
      val directories            = manifest.outputs.groupMap(_.part)(_.path)
      lazy val referenced        = Linkage.of(listed.flatMap(_._2)).classes
      def named(product: Output) = directories.getOrElse(product.part, Vector.empty).find(product.path.startsWith(_))
        .map(_.relativize(product.path).toString.replace(File.separatorChar, '/').replaceFirst("\\.(class|tasty)$", ""))
      missing.filter(product => emptied(product.part) || named(product).exists(referenced))
    }
  }

  private def compiledFile(file: Path): Boolean = Set(".class", ".tasty").exists(file.toString.endsWith(_))

  private def classesBy(listed: Vector[(Output, Vector[Path])], divided: Boolean): Map[String, Output] =
    if (!divided) Map.empty
    else
      listed.reverse.flatMap((output, files) =>
        files.filter(compiledFile(_)).map(file =>
          output.path.relativize(file).toString.replace(File.separatorChar, '/') -> output
        )
      ).toMap

  // The path of a source below its source root, or its file name where it stands in none, which a platform's sources
  // share with the JVM's when they stand for them.
  private def sourceSet(path: String): String = {
    val parts = path.split('/')
    val root  = parts.indexWhere(part => part == "scala" || part.startsWith("scala-"))
    parts.drop(if (root < 0) parts.length - 1 else root + 1).mkString("/")
  }

  // TASTy names sources relative to the build root, which the reader resolves against the working directory.
  private def relativePaths(manifest: Manifest): Vector[(String, Path)] = manifest.root.toVector.flatMap { root =>
    val base      = root.toAbsolutePath.normalize
    val generated =
      manifest.generated.flatMap(path => if (Files.isDirectory(path)) Outputs.files(path) else Vector(path))
    (manifest.sources.map(_.path) ++ generated).map(_.toAbsolutePath.normalize).filter(_.startsWith(base)).map(file =>
      base.relativize(file).toString.replace(File.separatorChar, '/') -> file
    )
  }

  private enum Owned(val collector: Collector.Outcome) {
    case Twin(own: Collector.Outcome, stands: String => Boolean)    extends Owned(own)
    case Copy(group: Collector.Outcome, repeats: String => Boolean) extends Owned(group)

    def uses: Option[String => Boolean] = this match {
      case Twin(_, stands) => Some(stands)
      case Copy(_, _)      => None
    }

    def definitions: Option[String => Boolean] = this match {
      case Twin(_, _)       => None
      case Copy(_, repeats) => Some(repeats)
    }
  }

  private case class Twinned(
      reading: Twins.Reading,
      own: Collector.Outcome,
      copies: Collector.Outcome,
      problems: Vector[String],
      notes: Vector[String]
  )

  private class Reader(phase: Collector, tastyPaths: Vector[(String, Path)]) extends Driver {
    override protected def newCompiler(using Context): Compiler = Reading(phase, tastyPaths)
  }

  private class Reading(phase: Collector, tastyPaths: Vector[(String, Path)]) extends TASTYCompiler {
    override protected def frontendPhases: List[List[Phase]]  = List(List(Unpickling(phase, tastyPaths)))
    override protected def picklerPhases: List[List[Phase]]   = Nil
    override protected def transformPhases: List[List[Phase]] = Nil
    override protected def backendPhases: List[List[Phase]]   = Nil
  }

  // Collection runs in the reading phase: the compiler skips later phases once any class fails to read, and one
  // class the compiler cannot read back must not hide the rest of the build.
  private class Unpickling(collector: Collector, tastyPaths: Vector[(String, Path)]) extends ReadTasty {
    override def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] = {
      tastyPaths.foreach((name, path) => ctx.getFile(path.toString).foreach(file => ctx.base.files(name) = file))
      val read = units.flatMap { unit =>
        try readTASTY(unit)(using ctx.fresh.setCompilationUnit(unit)).toList
        catch {
          case NonFatal(error) =>
            collector.failed(s"$unit could not be read", error)
            Nil
        }
      }
      collector.runOn(read)
    }
  }

  // The purity model of a build whose code has no TASTy to read, from the bytecode summaries of its classes.
  object BytecodePurity {

    /** The methods of the classes of `nodes`, which name the types of the build, with their verdicts. */
    def model(summaries: BytecodeEffects.Summaries, nodes: Map[String, Node]): Purity.Model =
      Purity.Model(
        Vector.empty,
        Vector.empty,
        Vector.empty,
        summaries.owned((method, synthetic) =>
          !synthetic && method.name != "<clinit>" && nodes.contains(Keys.dotted(method.owner))
        ).flatMap { entry =>
          val owner = Keys.dotted(entry.method.owner)
          nodes.get(owner).map { node =>
            val ordered = Purity.ranked(entry.summary.certain)
            entry.key -> Purity.Method(
              owner,
              entry.key,
              0,
              Purity.verdictOf(ordered),
              Purity.observedOf(ordered),
              entry.role,
              node.suppressed
            )
          }
        }.toMap,
        library = 0
      )
  }
}
