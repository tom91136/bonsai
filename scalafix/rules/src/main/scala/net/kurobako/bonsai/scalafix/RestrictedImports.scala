package net.kurobako.bonsai.scalafix

import scala.meta.*
import scalafix.v1.*

/** Flags imports in main sources from `.testing.` or `.testkit.` packages, and from external `.internal.` packages. */
class RestrictedImports extends SemanticRule("RestrictedImports") {
  private val TestingSegments = Set("testing", "testkit")

  override def fix(using document: SemanticDocument): Patch =
    if (definitions.testSource(document.input)) Patch.empty
    else
      document.tree.collect {
        case importer: Importer
            if importer.parent.exists(_.is[Import]) && !importer.importees.forall(_.is[Importee.Unimport]) =>
          checkImporter(importer)
      }.flatten.asPatch

  private def checkImporter(importer: Importer)(using SemanticDocument): List[Patch] = {
    val own = ownPrefix(importer)
    packageOf(importer.ref.symbol.value).flatMap(diagnose(_, own, importer.pos)) match {
      case Some(patch) => List(patch)
      case None        =>
        importer.importees.flatMap {
          case importee @ Importee.Name(name)      => checkImportee(name, own, importee.pos)
          case importee @ Importee.Rename(name, _) => checkImportee(name, own, importee.pos)
          case _                                   => None
        }
    }
  }

  private def checkImportee(name: Name, own: Option[List[String]], pos: Position)(using
      SemanticDocument
  ): Option[Patch] =
    Option.when(name.symbol.value.endsWith("/"))(name.symbol.value).flatMap(diagnose(_, own, pos))

  private def diagnose(pkg: String, own: Option[List[String]], pos: Position): Option[Patch] = {
    val segments = pkg.split('/').toList.filter(_.nonEmpty)
    val dotted   = segments.mkString(".")
    if (segments.exists(TestingSegments))
      Some(
        lint(
          "testing-import",
          s"main source imports from test package $dotted; move test helpers to a test source or use the library's main API",
          pos
        )
      )
    else if (segments.contains("internal") && !own.exists(segments.startsWith(_)))
      Some(
        lint(
          "internal-import",
          s"main source imports from external internal package $dotted; use the library's public API instead",
          pos
        )
      )
    else None
  }

  private def packageOf(symbol: String): Option[String] = {
    val slash = symbol.lastIndexOf('/')
    Option.when(slash >= 0)(symbol.substring(0, slash + 1))
  }

  @annotation.tailrec
  private def collectPackages(tree: Tree, acc: List[List[String]]): List[String] = tree.parent match {
    case Some(pkg: Pkg) => collectPackages(pkg, PackageNaming.segments(pkg.ref) :: acc)
    case Some(other)    => collectPackages(other, acc)
    case None           => acc.flatten
  }

  private def ownPrefix(importer: Importer): Option[List[String]] = {
    val segments = collectPackages(importer, Nil)
    Option.when(segments.nonEmpty)(segments.take(2))
  }
}
