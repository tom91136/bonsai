package net.kurobako.bonsai.analysis

import scala.util.Using

/** Public givens defined where the implicit scope cannot find them. One for a type of another module that cannot see
  * the type class is allowed, as it cannot move into the companion of that type.
  */
object OrphanGivens {

  private val Message =
    "an instance outside the companions of its types must be imported and may differ between call " +
      "sites; for types the project does not own, suppress with `@SuppressWarnings(Array(\"bonsai:orphan-given\"))`"

  case class Home(module: String, scope: Output.Scope)

  enum TypeClass {
    case Built(module: String)
    case Library(binary: String)
  }

  case class Instance(at: Declared, module: String, typeClass: TypeClass, arguments: Vector[Home]) {

    def twinned(of: String => String): Instance = copy(
      module = of(module),
      typeClass = typeClass match {
        case TypeClass.Built(home) => TypeClass.Built(of(home))
        case library               => library
      },
      arguments = arguments.map(home => home.copy(module = of(home.module)))
    )
  }

  def movable(instances: Vector[Instance], manifest: Manifest): Vector[Instance] = {
    val requires = manifest.requires
    val wanted   = instances.flatMap(instance =>
      instance.typeClass match {
        case TypeClass.Library(binary) => instance.arguments.map(_ -> binary)
        case TypeClass.Built(_)        => Vector.empty
      }
    )
    val held = wanted.distinct.groupMap(_._1)(_._2).map { (home, binaries) =>
      val classpath = manifest.classpath.getOrElse(
        home.module -> home.scope,
        manifest.classpath.getOrElse(home.module -> Output.Scope.Main, Vector.empty)
      )
      home -> ClassSource.of(Vector.empty, classpath, None).fold(
        _ => Set.empty[String],
        Using.resource(_)(source => binaries.filter(binary => source.bytes(binary).isDefined).toSet)
      )
    }
    def sees(home: Home, typeClass: TypeClass) = typeClass match {
      case TypeClass.Built(module)   => module == home.module || requires.get(home.module).exists(_(module))
      case TypeClass.Library(binary) => binary.startsWith("java/") || binary.startsWith("javax/") || held(home)(binary)
    }
    instances.filterNot(instance =>
      instance.arguments.nonEmpty &&
        instance.arguments.forall(home => home.module != instance.module && !sees(home, instance.typeClass))
    )
  }

  def findings(instances: Vector[Instance], nodes: Map[String, Node]): Vector[Finding] =
    Declared.findings(Finding.Rule.OrphanGiven, Message, instances.map(_.at), nodes)
}
