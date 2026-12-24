package net.kurobako.bonsai.analysis

/** Declarations private to a package, whose access a private declaration or namespace would restrict further. A tier is
  * a package that spans several modules; plain `private` cannot express access across a module boundary, so qualifying
  * with one is allowed, as is a member that only the tests of its module use from outside its file.
  */
object PackagePrivate {

  private val Message = "use plain private, no modifier, or a private namespace instead of package-qualified private"

  case class Declaration(
      key: String,
      node: String,
      name: String,
      qualifier: String,
      module: String,
      file: String,
      line: Int,
      calls: Vector[String],
      suppressed: Set[String]
  )

  case class Reference(key: String, module: String, scope: Output.Scope, file: String)

  object Model {
    val empty: Model = Model(Vector.empty, Set.empty)
  }

  case class Model(declarations: Vector[Declaration], references: Set[Reference]) {

    def joined(other: Model): Model = Model(declarations ++ other.declarations, references ++ other.references)

    def twinned(of: String => String): Model = Model(
      declarations.map(declaration => declaration.copy(module = of(declaration.module))),
      references.map(reference => reference.copy(module = of(reference.module)))
    )

    def calledFromJava(
        calls: Map[String, Set[Use]],
        edges: Map[String, Set[String]],
        bodies: Map[Use, Set[String]],
        nodes: Map[String, Node]
    ): Model = {
      def referring(key: String, caller: String) =
        nodes.get(caller).map(node => Reference(key, node.module, node.scope, node.source))
      // Java code names an object as it names a class, which the key of the object marks apart.
      val types = declarations.filter(_.calls.isEmpty).groupMap(_.key.stripSuffix("$"))(_.key)
      val named = for {
        (caller, targets) <- edges.view ++ bodies.view.map((use, targets) => use.node -> targets)
        target            <- targets
        key               <- types.getOrElse(target, Vector.empty)
        reference         <- referring(key, caller)
      } yield reference
      val called = for {
        declaration <- declarations.view
        method      <- declaration.calls
        use         <- calls.getOrElse(method, Set.empty)
        reference   <- referring(declaration.key, use.node)
      } yield reference
      copy(references = references ++ named ++ called)
    }
  }

  def findings(model: Model, nodes: Map[String, Node], tiers: Set[String]): Vector[Finding] = {
    val uses                                = model.references.groupBy(_.key)
    def onlyTests(declaration: Declaration) = {
      val outside = uses.getOrElse(declaration.key, Set.empty).filter(_.file != declaration.file)
      outside.nonEmpty &&
      outside.forall(use => use.scope == Output.Scope.Test && use.module == declaration.module)
    }
    model.declarations.distinctBy(declaration => (declaration.file, declaration.line, declaration.name))
      .filterNot(declaration => tiers(declaration.qualifier) || onlyTests(declaration))
      .flatMap(declaration =>
        nodes.get(declaration.node).map(node =>
          Finding(
            Finding.Rule.PackagePrivate,
            node.copy(line = declaration.line),
            s"${declaration.name}: $Message",
            suppressed = declaration.suppressed
          )
        )
      )
  }
}
