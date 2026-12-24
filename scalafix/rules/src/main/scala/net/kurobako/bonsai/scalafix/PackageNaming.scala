package net.kurobako.bonsai.scalafix

import metaconfig.Configured
import scala.meta.*
import scala.util.matching.Regex
import scalafix.v1.*

object PackageNaming {
  private val Tests    = Vector("Suite", "Spec", "Test")
  val Versioned: Regex = "v\\d+(_\\d+)*".r

  def segments(reference: Term.Ref): List[String] = reference match {
    case Term.Name(value)                           => List(value)
    case Term.Select(qualifier: Term.Ref, selected) => segments(qualifier) :+ selected.value
    case _                                          => Nil
  }

  def lastSegment(pkg: Pkg): Option[String] = segments(pkg.ref).filterNot(Versioned.matches(_)).lastOption

  def redundant(stat: Stat, pkg: Pkg): Option[Name] =
    lastSegment(pkg).flatMap(last => declaredName(stat).filter(declared => repeats(declared.value, last)))

  private def declaredName(stat: Stat): Option[Name] = stat match {
    case declared: Defn.Class  => Some(declared.name)
    case declared: Defn.Trait  => Some(declared.name)
    case declared: Defn.Object => Some(declared.name)
    case declared: Defn.Enum   => Some(declared.name)
    case _                     => None
  }

  // `sass.SASSParser` and `parser.ParserState` repeat their package; the package itself or a longer word does not.
  private def repeats(declared: String, segment: String): Boolean =
    declared.length > segment.length && declared.toLowerCase.startsWith(segment.toLowerCase) &&
      declared.charAt(segment.length).isUpper && !Tests.exists(declared.endsWith(_))
}

/** Version numbers in package names, which move every file on a version change, and type names that repeat the name of
  * their package, unless the shorter name is taken by an import of the file or by the package itself.
  */
class PackageNaming private (classpath: CompileClasspath) extends SyntacticRule("PackageNaming") {
  def this() = this(CompileClasspath(Nil))

  override def withConfiguration(config: Configuration): Configured[Rule] =
    Configured.Ok(PackageNaming(CompileClasspath(config.scalacClasspath)))

  override def afterComplete(): Unit = classpath.close()

  override def fix(using document: SyntacticDocument): Patch = {
    val imports = document.tree.collect { case importer: Importer => importer }
    document.tree.collect {
      case pkg: Pkg =>
        val versions = PackageNaming.segments(pkg.ref).collect {
          case segment @ PackageNaming.Versioned(_*) =>
            lint(
              "versioned-package",
              s"package segment $segment pins a version; keep one version per module instead",
              pkg.ref.pos
            )
        }
        val prefix = PackageNaming.lastSegment(pkg).toList.flatMap { last =>
          pkg.body.stats.flatMap(stat =>
            PackageNaming.redundant(stat, pkg).filterNot(declared =>
              taken(declared.value.drop(last.length), pkg, imports)
            ).map(declared =>
              lint("redundant-prefix", s"${declared.value} repeats its package name $last", declared.pos)
            )
          )
        }
        (versions ++ prefix).asPatch
    }.asPatch
  }

  private def taken(name: String, pkg: Pkg, imports: List[Importer]): Boolean = {
    val packages = (pkg :: ancestry.ancestors(pkg)).reverse.collect { case outer: Pkg => outer }
      .flatMap(outer => PackageNaming.segments(outer.ref))
    pkg.body.stats.exists(declares(_, name)) || onClasspath((packages :+ name).mkString("/")) ||
    imports.exists(importer => imported(importer, name, packages))
  }

  private def declares(stat: Stat, name: String): Boolean = stat match {
    case declared: Member.Type => declared.name.value == name
    case declared: Defn.Object => declared.name.value == name
    case _                     => false
  }

  @annotation.tailrec
  private def onClasspath(binary: String): Boolean =
    classpath.defines(binary) || classpath.defines(binary + "$") || {
      val slash = binary.lastIndexOf('/')
      slash >= 0 && onClasspath(binary.updated(slash, '$'))
    }

  private def imported(importer: Importer, name: String, packages: List[String]): Boolean = {
    val named = importer.importees.exists {
      case Importee.Name(imported)      => imported.value == name
      case Importee.Rename(_, imported) => imported.value == name
      case _                            => false
    }
    def excluded = importer.importees.exists {
      case Importee.Unimport(hidden)  => hidden.value == name
      case Importee.Rename(hidden, _) => hidden.value == name
      case _                          => false
    }
    def wildcard = importer.importees.exists(_.is[Importee.Wildcard]) && !excluded && {
      val path = PackageNaming.segments(importer.ref).filterNot(_ == "_root_")
      packages.inits.exists(prefix => onClasspath((prefix ++ path :+ name).mkString("/")))
    }
    named || wildcard
  }
}
