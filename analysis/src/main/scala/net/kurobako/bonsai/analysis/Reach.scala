package net.kurobako.bonsai.analysis

import java.nio.file.Path
import net.kurobako.bonsai.analysis.ClassFiles.*
import org.objectweb.asm.Type
import scala.collection.mutable
import scala.reflect.NameTransformer

object Reach {

  /** Nothing is known to be dead. */
  val empty: Reach = Reach(Set.empty, Set.empty, Set.empty, Set.empty)

  private val MissingJdk =
    "the manifest names no jdk; regenerate it with the build plugin of this release (sbt: bonsaiAnalyse, maven: " +
      "bonsai:analyse), which writes a jdk line"

  private val TopLevel = "$package"

  /** The reach of a build and the class files that could not be read. */
  case class Reached(reach: Reach, unread: Vector[String])

  private enum Status {
    case Dead, Tested, Main

    def max(other: Status): Status = if (ordinal >= other.ordinal) this else other
  }

  /** The classes of the build, read from its outputs, its classpath and its JDK. */
  def source(manifest: Manifest): Either[String, ClassSource] =
    manifest.jdk.toRight(MissingJdk).flatMap(jdk =>
      ClassSource.of(outputsOf(manifest).map(_.path), librariesOf(manifest), Some(jdk))
    )

  private def outputsOf(manifest: Manifest): Vector[Output] =
    manifest.outputs.filterNot(output => manifest.platforms(output.module))

  private def librariesOf(manifest: Manifest): Vector[Path] =
    manifest.classpath.filterNot { case ((module, _), _) =>
      manifest.platforms(module)
    }.values.flatten.toVector.distinct

  /** The program of a build as its class files run it: the calls from where the roots of its graph enter it, and the
    * effects of the methods they reach that have no TASTy.
    */
  case class Calls(
      world: ClassWorld,
      graph: CallGraph,
      summaries: BytecodeEffects.Summaries,
      classes: Map[String, Output.Scope],
      bodied: Map[String, Vector[Method]],
      entered: Set[Root]
  )

  // Links the classes of a build to the graphs read from its sources. Every graph enters all the tests of the build,
  // so the walk from them runs once and each link continues from a copy of it.
  private[analysis] class Linker(manifest: Manifest, world: ClassWorld) {
    private lazy val classes = classesOf(outputsOf(manifest))

    private lazy val bodied =
      classes.keys.toVector.map(name => name -> world.get(name).toVector.flatMap(_.methods)).toMap

    private lazy val tests = (for {
      (name, scope) <- classes.toVector if scope == Output.Scope.Test
      method        <- bodied(name) if !method.isAbstract
    } yield Reference(name, method.name, method.descriptor)).toSet

    private lazy val tested = {
      val walk = CallGraph.Walk(world, classes.contains(_))
      walk.extend(Set.empty, tests)
      walk
    }

    def link(graph: Graph): Calls = {
      val entered = graph.roots.filter(root => graph.nodes.get(root.name).isProduction)
      val roots   = CallGraph.roots(
        graph.copy(roots = entered ++ twinned(graph, manifest.platforms, Output.Scope.Main)),
        world
      ) ++ CallGraph.named(graph.framework.filter(use => graph.nodes.get(use.node).isProduction), world)
      val testRoots = tests ++
        CallGraph.roots(graph.copy(roots = twinned(graph, manifest.platforms, Output.Scope.Test)), world)
      val walk = tested.fork()
      @annotation.tailrec
      def settle(mains: Set[Reference], testing: Set[Reference]): CallGraph = {
        walk.extend(mains, testing)
        val calls = walk.result()
        val state = survey(world, calls, classes, bodied, entered, graph)
        val more  = reading(graph, Expansion(graph, state.main, state.dead ++ state.tested), world)
        val extra = reading(graph, Expansion(graph, state.every, state.dead), world)
        if (more.subsetOf(mains) && extra.subsetOf(testing)) calls
        else settle(mains ++ more, testing ++ extra)
      }
      val callGraph = settle(roots, testRoots)
      Calls(world, callGraph, BytecodeEffects.summarise(world, callGraph), classes, bodied, entered)
    }
  }

  private def classesOf(outputs: Vector[Output]): Map[String, Output.Scope] =
    outputs.flatMap { output =>
      Outputs.files(output.path).collect {
        case file if file.toString.endsWith(".class") =>
          output.path.relativize(file).toString.replace(java.io.File.separatorChar, '/').stripSuffix(".class") ->
            output.scope
      }
    }.toMap

  /** The reach of the build `graph` describes, from the calls its classes make. */
  def of(linked: Calls, graph: Graph): Reached = {
    val Calls(world, calls, _, classes, bodied, entered) = linked
    val state                                            = survey(world, calls, classes, bodied, entered, graph)
    val unread                                           = world.unreadable.collect {
      case (name, error) if classes.contains(name) =>
        s"class file ${name.replace('/', '.')} could not be read: $error"
    }
    val reflected = Expansion(graph, state.every, state.dead).reflected
    val reach = Reach(graph.nodes.keySet -- state.every, state.every -- state.main, state.dead, state.tested, reflected)
    Reached(reach, unread.toVector.sorted)
  }

  private case class Survey(dead: Set[String], tested: Set[String], every: Set[String], main: Set[String])

  private def survey(
      world: ClassWorld,
      calls: CallGraph,
      classes: Map[String, Output.Scope],
      bodied: Map[String, Vector[Method]],
      entered: Set[Root],
      graph: Graph
  ): Survey = {
    val naming  = Naming(graph.nodes)
    val methods = mutable.Map.empty[String, Status]
    val reached = mutable.Set.empty[String]
    val ran     = mutable.Set.empty[String]
    val named   = mutable.Set.empty[String]
    classes.keys.foreach { name =>
      val states = bodied(name).map { method =>
        val reference = Reference(name, method.name, method.descriptor)
        if (!calls.reachable(reference)) Status.Dead
        else if (calls.testOnly(reference)) Status.Tested
        else Status.Main
      }
      world.get(name).filterNot(_.tasty).foreach { file =>
        bodied(name).zip(states).filter(_._2 == Status.Main).foreach((method, _) => named ++= referenced(method))
        if (states.contains(Status.Main) || calls.instantiated(name) && !calls.testInstantiated(name))
          named ++= file.fields.flatMap(field => typeNames(Type.getType(field.descriptor)))
      }
      bodied(name).zip(states).foreach { (method, state) =>
        if (!method.isAbstract) {
          val key = world.key(Reference(name, method.name, method.descriptor))
          methods.update(key, methods.get(key).fold(state)(_.max(state)))
        }
        naming.ofMethod(name, method.name).foreach { top =>
          if (state != Status.Dead) reached += top
          if (state == Status.Main) ran += top
        }
      }
      val created = calls.instantiated(name)
      naming.ofClass(name).foreach { node =>
        if (created || states.exists(_ != Status.Dead)) reached += node
        if ((created && !calls.testInstantiated(name)) || states.contains(Status.Main)) ran += node
      }
    }
    named.flatMap(naming.ofClass(_)).foreach { node =>
      reached += node
      ran += node
    }
    val keys   = methods.groupMap(_._2)(_._1).view.mapValues(_.toSet).toMap
    val dead   = keys.getOrElse(Status.Dead, Set.empty)
    val tested = keys.getOrElse(Status.Tested, Set.empty)
    val rooted = entered.map(_.name)
    val checks = graph.nodes.values.collect { case node if node.test => node.name }
    val every  = closure(reached ++ rooted ++ checks, graph, use => use.method.forall(!dead(_)))
    val main   = closure(ran ++ rooted, graph, use => use.method.forall(key => !dead(key) && !tested(key)))
    Survey(dead, tested, every, main)
  }

  // The classes a method of a class without TASTy names: those it calls, creates a lambda of, and reads fields of.
  private def referenced(method: Method): Set[String] =
    method.invocations.map(_.owner).toSet ++ method.lambdas.flatMap(lambda => lambda.interface +: lambda.markers) ++
      method.fields.flatMap(access => access.owner +: typeNames(Type.getType(access.descriptor))) ++
      typeNames(Type.getMethodType(method.descriptor))

  private def typeNames(tpe: Type): Seq[String] = tpe.getSort match {
    case Type.OBJECT => Seq(tpe.getInternalName)
    case Type.ARRAY  => typeNames(tpe.getElementType)
    case Type.METHOD => (tpe.getReturnType +: tpe.getArgumentTypes.toSeq).flatMap(typeNames(_))
    case _           => Seq.empty
  }

  private def reading(graph: Graph, expansion: Expansion, world: ClassWorld): Set[Reference] =
    CallGraph.named(expansion.splices, world) ++
      CallGraph.roots(graph.copy(roots = expansion.reflected.map(Root(_, Root.Kind.Reflective))), world)

  private def twinned(graph: Graph, platforms: Set[String], scope: Output.Scope): Set[Root] =
    for {
      node   <- graph.nodes.values.toSet if platforms(node.module) && node.scope == scope
      target <- graph.edges.getOrElse(node.name, Set.empty)
      if graph.nodes.get(target).exists(other => !platforms(other.module))
    } yield Root(target, Root.Kind.Exported)

  private def closure(seeds: collection.Set[String], graph: Graph, running: Use => Boolean): Set[String] = {
    val inside  = graph.bodies.toVector.groupMap(_._1.node)(entry => entry)
    val visited = mutable.Set.empty[String]
    val pending = mutable.Queue.empty[String]
    @annotation.tailrec
    def enter(name: Option[String]): Unit = name match {
      case Some(found) if visited.add(found) =>
        pending.enqueue(found)
        enter(graph.nodes.get(found).flatMap(_.outer))
      case _ => ()
    }
    seeds.foreach(name => enter(Some(name)))
    while (pending.nonEmpty) {
      val node = pending.dequeue()
      graph.declared.getOrElse(node, Set.empty).foreach(target => enter(Some(target)))
      inside.getOrElse(node, Vector.empty).foreach((use, targets) =>
        if (running(use)) targets.foreach(target => enter(Some(target)))
      )
    }
    visited.toSet
  }

  private class Expansion(graph: Graph, reached: Set[String], blocked: Set[String]) {
    private def inside(caller: Use, live: Set[String]): Boolean =
      reached(caller.node) && caller.method.forall { method =>
        if (graph.inlines.contains(method)) live(method) else !blocked(method)
      }

    @annotation.tailrec
    private def settle(live: Set[String]): Set[String] = {
      val next = graph.inlines.collect { case (key, callers) if callers.exists(inside(_, live)) => key }.toSet
      if (next == live) live else settle(next)
    }

    private val live = settle(Set.empty)

    val splices: Set[Use] = live.flatMap(graph.splices.getOrElse(_, Set.empty))

    val reflected: Set[String] = for {
      key            <- live.intersect(graph.macros)
      (caller, node) <- graph.arguments.getOrElse(key, Set.empty) if inside(caller, live)
    } yield node
  }

  private class Naming(nodes: Map[String, Node]) {

    private def wrapper(binary: String): Boolean = binary.stripSuffix("$").endsWith(TopLevel)

    private def packaged(binary: String): String = {
      val slash = binary.lastIndexOf('/')
      if (slash < 0) "" else binary.take(slash + 1).replace('/', '.')
    }

    /** The node of a class: the longest prefix of its name, read as nested types, that the graph holds. */
    def ofClass(binary: String): Option[String] =
      Option.unless(wrapper(binary)) {
        val segments = binary.drop(binary.lastIndexOf('/') + 1).split('$').filter(_.nonEmpty).toVector
        segments.inits.filter(_.nonEmpty).map(prefix => packaged(binary) + prefix.mkString(".")).find(nodes.contains(_))
      }.flatten

    /** The node of the top-level definition that a method of the wrapper class of its file stands for. */
    def ofMethod(binary: String, method: String): Option[String] =
      Option.when(wrapper(binary)) {
        Vector(method, method.takeWhile(_ != '$')).map(name => packaged(binary) + NameTransformer.decode(name))
          .find(nodes.contains(_))
      }.flatten
  }
}

/** What the program can run, from the classes of the build: the nodes and methods no root reaches, and those only the
  * tests reach. A node a node-level reference keeps alive, as a type named only in a type position is, is live, and a
  * method that no class file of the build keys alike, as the code of a platform twin or an inline method, is too.
  *
  * Methods are named by `Keys`, so the uses the sources record meet the methods the bytecode runs.
  *
  * `reflected` holds the types the live expansions of macros name in their type arguments, which the macros read member
  * by member, so that every member of each is entered.
  */
case class Reach(
    dead: Set[String],
    tested: Set[String],
    deadMethods: Set[String],
    testedMethods: Set[String],
    reflected: Set[String] = Set.empty
) {

  /** Whether any root, the tests included, reaches the node. */
  def live(node: String): Boolean = !dead(node)

  /** Whether a root other than a test reaches the node. */
  def main(node: String): Boolean = !dead(node) && !tested(node)

  /** Whether any root reaches the code the use is in. */
  def liveUse(use: Use): Boolean = live(use.node) && use.method.forall(!deadMethods(_))

  /** Whether a root other than a test reaches the code the use is in. */
  def mainUse(use: Use): Boolean = liveUse(use) && main(use.node) && use.method.forall(!testedMethods(_))
}
