package net.kurobako.bonsai.scalafix

import scala.meta.*
import scala.meta.internal.semanticdb.Scala.*
import scala.util.control.NonFatal
import scalafix.v1.*

private object definitions {
  def public(mods: List[Mod]): Boolean = !mods.exists {
    case _: Mod.Private | _: Mod.Protected => true
    case _                                 => false
  }

  /** Whether `mods` carry an annotation named `name`, written bare or qualified. */
  def annotated(mods: List[Mod], name: String): Boolean = mods.exists {
    case Mod.Annot(init) =>
      init.tpe match {
        case Type.Name(annotation)                 => annotation == name
        case Type.Select(_, Type.Name(annotation)) => annotation == name
        case _                                     => false
      }
    case _ => false
  }

  private val TestSuffixes = Vector("Suite.scala", "Spec.scala", "Test.scala", "Tests.scala", ".test.scala")
  private val TestSegments = Vector("/src/test/", "/src/it/", "/src/sbt-test/")
  private val TestPrefixes = Vector("src/test/", "src/it/", "src/sbt-test/")

  /** The path of the file an input names, or nothing for an input that is not a file. */
  def path(input: Input): String = input match {
    case file: Input.File        => file.path.toString
    case file: Input.VirtualFile => file.path
    case _                       => ""
  }

  /** Whether `input` names a test source, by its directory or Scala test file suffix. */
  def testSource(input: Input): Boolean = {
    val normalized = path(input).replace('\\', '/')
    TestSegments.exists(normalized.contains) ||
    TestPrefixes.exists(normalized.startsWith) ||
    TestSuffixes.exists(normalized.endsWith)
  }

  def has[M <: Mod](mods: List[Mod])(using tag: scala.reflect.ClassTag[M]): Boolean =
    mods.exists(tag.runtimeClass.isInstance(_))

  def parameters(definition: Defn.Def): List[Term.Param] = explicit(definition.paramClauseGroups)

  def explicit(groups: List[Member.ParamClauseGroup]): List[Term.Param] =
    groups.flatMap(_.paramClauses.flatMap(clause => if (clause.mod.nonEmpty) Nil else clause.values))

  /** The symbol of a declared type, looking through application and annotations. */
  @annotation.tailrec
  def symbol(tpe: Type)(using SemanticDocument): Symbol = tpe match {
    case application: Type.Apply => symbol(application.tpe)
    case Type.Annotate(base, _)  => symbol(base)
    case other                   => other.symbol
  }

  /** The name of the class file of a global class, or of an object less its `$`. */
  def binaryName(symbol: String): String =
    if (symbol.owner.isPackage) symbol.owner.stripSuffix("/").replace('/', '.') + "." + symbol.desc.value
    else binaryName(symbol.owner) + "$" + symbol.desc.value

  /** The companion object of a class or trait symbol, or none of none. */
  def companion(cls: Symbol): Symbol = if (cls.isNone) cls else Symbol(cls.value.stripSuffix("#") + ".")

  /** The information of a symbol, or none when the symbol table cannot read its class file, as for JDK classes on a JDK
    * newer than the ASM the symbol table reads them with.
    */
  def info(symbol: Symbol)(using SemanticDocument): Option[SymbolInformation] =
    try symbol.info
    catch {
      case NonFatal(_) => None
    }

  /** The symbols with their supertypes, transitively. */
  def lineage(roots: List[Symbol])(using SemanticDocument): Set[Symbol] = {
    @annotation.tailrec
    def visit(frontier: List[Symbol], seen: Set[Symbol]): Set[Symbol] = frontier match {
      case Nil                            => seen
      case symbol :: rest if seen(symbol) => visit(rest, seen)
      case symbol :: rest                 =>
        val supertypes = info(symbol).map(_.signature).collect { case ClassSignature(_, parents, _, _) =>
          parents.collect { case TypeRef(_, parent, _) => parent }
        }
        visit(supertypes.getOrElse(Nil) ::: rest, seen + symbol)
    }
    visit(roots, Set.empty)
  }

  /** Whether a class or object, or any supertype of it, declares a member called `name`. */
  def declares(owner: Symbol, name: String)(using SemanticDocument): Boolean =
    lineage(List(owner)).exists(symbol =>
      info(symbol).map(_.signature).exists {
        case ClassSignature(_, _, _, declarations) => declarations.exists(_.displayName == name)
        case _                                     => false
      }
    )

  private def mayDeclare(roots: List[Symbol], name: String)(using SemanticDocument): Boolean =
    lineage(roots).exists(parent =>
      info(parent).map(_.signature) match {
        case Some(ClassSignature(_, _, _, declarations)) => declarations.exists(_.displayName == name)
        case _                                           => true
      }
    )

  /** Whether a parent of `template`, or any supertype of it, declares a member called `name`, or has members that
    * cannot be read, as for classes compiled by Scala 3, which the symbol table does not read.
    */
  def mayInherit(template: Template, name: String)(using SemanticDocument): Boolean =
    mayDeclare(template.inits.map(init => symbol(init.tpe)), name)

  /** Whether a wildcard import from `ref` may bring a member named `name` into scope. */
  def mayImport(ref: Term.Ref, name: String)(using SemanticDocument): Boolean = {
    val owner = ref.symbol
    if (owner.isNone) true
    else if (owner.value.endsWith("/"))
      info(Symbol(s"${owner.value}$name#")).isDefined || info(Symbol(s"${owner.value}$name.")).isDefined
    else {
      val roots = info(owner).map(_.signature) match {
        case Some(_: ClassSignature) => List(owner)
        case _                       => valueType(owner).toList
      }
      roots.isEmpty || mayDeclare(roots, name)
    }
  }

  /** Whether the term names a method that takes arguments, which the compiler eta expands where a function is wanted.
    */
  def methodReference(term: Term)(using SemanticDocument): Boolean = term match {
    case reference: (Term.Name | Term.Select) =>
      info(reference.symbol).map(_.signature).exists {
        case MethodSignature(_, parameterLists, _) =>
          parameterLists.filterNot(_.exists(parameter => parameter.isImplicit || parameter.isGiven)).exists(_.nonEmpty)
        case _ => false
      }
    case _ => false
  }

  @annotation.tailrec
  private def resolve(tpe: SemanticType, visited: Set[Symbol])(using SemanticDocument): Option[Symbol] = tpe match {
    case ExistentialType(inner, _)                       => resolve(inner, visited)
    case AnnotatedType(_, inner)                         => resolve(inner, visited)
    case ByNameType(inner)                               => resolve(inner, visited)
    case TypeRef(_, reference, _) if !visited(reference) =>
      info(reference).map(_.signature) match {
        case Some(TypeSignature(_, lower, upper)) if lower == upper => resolve(upper, visited + reference)
        case _                                                      => Some(reference)
      }
    case _ => None
  }

  // The type constructor of a value or parameterless method, through aliases.
  private def valueType(symbol: Symbol)(using SemanticDocument): Option[Symbol] =
    info(symbol).map(_.signature).flatMap {
      case ValueSignature(tpe)          => resolve(tpe, Set.empty)
      case MethodSignature(_, Nil, tpe) => resolve(tpe, Set.empty)
      case _                            => None
    }

  /** The type constructor of a named value, through aliases. */
  def typeSymbol(term: Term)(using SemanticDocument): Option[String] = (term match {
    case reference: (Term.Name | Term.Select) => Some(reference.symbol)
    case _                                    => None
  }).flatMap(valueType(_)).map(_.value)

  def arrayType(term: Term)(using SemanticDocument): Boolean = typeSymbol(term).contains("scala/Array#")

  def opaque(symbol: Symbol)(using SemanticDocument): Boolean = info(symbol).exists(_.isOpaque)

  def dealias(symbol: Symbol)(using SemanticDocument): Symbol =
    if (opaque(symbol)) symbol
    else
      info(symbol).map(_.signature) match {
        case Some(TypeSignature(_, lower, upper)) if lower == upper => resolve(upper, Set(symbol)).getOrElse(symbol)
        case _                                                      => symbol
      }

  def abstracted(symbol: Symbol)(using SemanticDocument): Boolean =
    info(symbol).map(_.signature) match {
      case Some(TypeSignature(_, lower, upper)) if lower != upper && !opaque(symbol) => !collection(upper)
      case _                                                                         => false
    }

  private def collection(bound: SemanticType)(using SemanticDocument): Boolean =
    resolve(bound, Set.empty).exists(reference =>
      lineage(List(reference)).contains(Symbol("scala/collection/IterableOnce#"))
    )

  /** Statements of an object, class or trait body. */
  def members(template: Template): List[Stat] = template.body.stats
}
