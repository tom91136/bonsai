package net.kurobako.bonsai.scalafix

import metaconfig.Configured
import scala.meta.*
import scala.meta.tokens.Token
import scalafix.v1.*

private object BannedSyntax {
  private def classOf(companion: Symbol): Symbol = Symbol(companion.value.stripSuffix(".") + "#")
}

/** Syntax and member bans. Allocation exemptions read the symbol information of the constructed type. */
class BannedSyntax private (classpath: CompileClasspath) extends SemanticRule("BannedSyntax") {
  def this() = this(CompileClasspath(Nil))

  override def withConfiguration(config: Configuration): Configured[Rule] =
    Configured.Ok(BannedSyntax(CompileClasspath(config.scalacClasspath)))

  override def afterComplete(): Unit = classpath.close()

  private val messages = Map(
    "explicit-new"       -> "use Scala 3 creator application syntax instead of explicit new",
    "explicit-new-array" -> "use Array.ofDim[T](n)",
    "intrinsic-lock"     -> "use an explicit java.util.concurrent lock",
    "no-iterator"        -> "use .view for lazy collection traversal or adapt the Java collection boundary",
    "product-traversal"  ->
      "match the domain's typed cases explicitly; reserve Product traversal for generic derivation boundaries",
    "final-class" -> "remove final from the class declaration; use open when extension is intended",
    "no-then"     -> "omit `then`; use parentheses or braces for conditionals"
  )

  private val iteratorMembers  = Set("iterator", "keysIterator", "valuesIterator")
  private val advancingMembers = Set("next", "hasNext")
  private val productTypes     = Set("Product", "scala.Product", "_root_.scala.Product")
  private val productMembers   =
    Set("productIterator", "productElement", "productElementNames", "productElementName", "productArity")

  private def ban(id: String, position: Position): Patch = lint(id, messages(id), position)

  private def definesApply(companion: Symbol)(using SemanticDocument): Boolean =
    definitions.declares(companion, "apply") || unread(companion, "$").exists(_.getMethods.exists(_.getName == "apply"))

  private def isCase(created: Symbol)(using SemanticDocument): Boolean =
    definitions.info(created).exists(_.isCase) ||
      unread(created, "").exists(_.getInterfaces.exists(_.getName == "scala.Product"))

  private def unread(symbol: Symbol, suffix: String)(using SemanticDocument): Option[Class[?]] =
    Option.when(symbol.isGlobal && definitions.info(symbol).isEmpty)(symbol.value).flatMap(value =>
      classpath.load(definitions.binaryName(value) + suffix)
    )

  // SemanticDB records no occurrence for the type after new when its type argument is inferred, so the type is taken
  // from the definition the expression sits in, or from another mention of its name in the file.
  private def constructed(term: Term.New)(using document: SemanticDocument): Symbol = {
    val symbol = definitions.symbol(term.init.tpe)
    if (!symbol.isNone) symbol
    else {
      val name = term.init.tpe.syntax
      ancestry.ancestors(term).collectFirst {
        case owner: Defn.Object if owner.name.value == name               => BannedSyntax.classOf(owner.name.symbol)
        case owner: (Defn.Class | Defn.Trait) if owner.name.value == name => owner.name.symbol
      }.orElse(document.tree.collect {
        case mention: Type.Name if mention.value == name && !mention.symbol.isNone => mention.symbol
      }.headOption).getOrElse(symbol)
    }
  }

  // the companion of a local class has a symbol of its own numbering, so it is found by name in the scopes around
  private def companionOf(term: Term.New, created: Symbol)(using SemanticDocument): Symbol =
    if (!created.isLocal) definitions.companion(created)
    else
      ancestry.ancestors(term).flatMap(scope => scope :: scope.children).collectFirst {
        case module: Defn.Object if named(term).contains(module.name.value) => module.name.symbol
      }.getOrElse(Symbol.None)

  private def named(term: Term.New): Option[String] = term.init.tpe match {
    case Type.Apply.After_4_6_0(Type.Name(name), _) => Some(name)
    case Type.Name(name)                            => Some(name)
    case _                                          => None
  }

  private def definesTerm(tree: Tree, name: String): Boolean = tree match {
    case definition: (Defn.Def | Decl.Def) => definition.name.value == name
    case definition: (Defn.Val | Decl.Val) => definition.pats.exists {
        case Pat.Var(Term.Name(value)) => value == name
        case _                         => false
      }
    case _ => false
  }

  private def shadowed(term: Term.New): Boolean = named(term).exists(name =>
    ancestry.ancestors(term).exists(ancestor =>
      definesTerm(ancestor, name) || ancestor.children.exists(definesTerm(_, name))
    )
  )

  private def reachesAnother(term: Term.New, created: Symbol, companion: Symbol)(using SemanticDocument): Boolean =
    named(term).exists { name =>
      val scopes                      = ancestry.ancestors(term)
      def packaged(pkg: Pkg): Boolean = {
        val path = (pkg :: ancestry.ancestors(pkg)).reverse.collect { case outer: Pkg => outer }
          .flatMap(outer => PackageNaming.segments(outer.ref)).map(_ + "/").mkString
        classpath.defines(s"$path$name$$")
      }
      scopes.view.flatMap(scope => scope :: scope.children).collectFirst {
        case module: Defn.Object if module.name.value == name => module.name.symbol != companion
        case cls: Defn.Class if cls.name.value == name && definitions.has[Mod.Case](cls.mods) =>
          cls.name.symbol != created
        case enumeration: Defn.Enum if enumeration.name.value == name => enumeration.name.symbol != created
      }.getOrElse(proxied(created, companion) && scopes.exists {
        case pkg: Pkg => packaged(pkg)
        case _        => false
      })
    }

  private def proxied(created: Symbol, companion: Symbol)(using SemanticDocument): Boolean =
    !isCase(created) && definitions.info(companion).isEmpty &&
      !(companion.isGlobal && classpath.defines(definitions.binaryName(companion.value) + "$"))

  // A case class's synthetic apply takes the constructor's arguments, so outside its companion creator application
  // reaches the same code, while inside a companion with a custom apply only new reaches the constructor.
  private def constructs(term: Term.New)(using SemanticDocument): Boolean = {
    val created   = constructed(term)
    val companion = companionOf(term, created)
    val reachable = !isCase(created) || ancestry.ancestors(term).exists {
      case owner: Defn.Object => owner.name.symbol == companion
      case _                  => false
    }
    shadowed(term) || reachesAnother(term, created, companion) || reachable && definesApply(companion)
  }

  private def arrayAllocation(term: Term.New): Boolean = term.init.tpe match {
    case Type.Apply.After_4_6_0(Type.Name("Array"), _) => true
    case _                                             => false
  }

  // A cursor advanced in its scope, or buffered, has no view equivalent.
  private def stateful(selection: Term.Select): Boolean = {
    val iterator = selection.parent match {
      case Some(call @ Term.Apply.After_4_6_0(`selection`, _)) => call
      case _                                                   => selection
    }
    iterator.parent match {
      case Some(Term.Select(qualifier, Term.Name("buffered"))) if qualifier eq iterator => true
      case Some(definition: Defn.Val) if definition.rhs eq iterator                     => bound(definition)
      case Some(definition: Defn.Var) if definition.body eq iterator                    => bound(definition)
      case _                                                                            => false
    }
  }

  private def bound(definition: Defn.Val | Defn.Var): Boolean = definition.pats match {
    case List(Pat.Var(Term.Name(name))) =>
      definition.parent.exists(_.collect {
        case Term.Select(Term.Name(`name`), Term.Name(member)) if advancingMembers(member) => member
      }.nonEmpty)
    case _ => false
  }

  override def fix(using document: SemanticDocument): Patch = {
    val trees = document.tree.collect {
      case term: Term.New if arrayAllocation(term) => ban("explicit-new-array", term.pos)
      case term: Term.New if !constructs(term)     => ban("explicit-new", term.pos)
      case Term.Apply.After_4_6_0(select @ Term.Select(_, Term.Name("synchronized")), _) =>
        ban("intrinsic-lock", select.name.pos)
      case Term.Apply.After_4_6_0(name @ Term.Name("synchronized"), _) =>
        ban("intrinsic-lock", name.pos)
      case selection @ Term.Select(_, Term.Name(name)) if iteratorMembers(name) && !stateful(selection) =>
        ban("no-iterator", selection.pos)
      case selection @ Term.Select(_, Term.Name(name)) if productMembers(name) =>
        ban("product-traversal", selection.pos)
      case pattern @ Pat.Typed(_, tpe) if productTypes(tpe.syntax) =>
        ban("product-traversal", pattern.pos)
      case definition: Defn.Class =>
        definition.mods.collect { case modifier: Mod.Final => ban("final-class", modifier.pos) }.asPatch
    }
    val keywords = document.tree.tokens.collect { case keyword: Token.KwThen => ban("no-then", keyword.pos) }
    (trees ++ keywords).asPatch
  }
}
