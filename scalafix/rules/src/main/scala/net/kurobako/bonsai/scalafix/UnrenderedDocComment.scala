package net.kurobako.bonsai.scalafix

import scala.meta.*
import scala.meta.tokens.Token
import scalafix.v1.*

/** Doc comments on a private declaration or a local definition, which Scaladoc does not render, so the comment says
  * nothing to a reader of the API. A plain comment says the same where the code is read.
  */
class UnrenderedDocComment extends SyntacticRule("UnrenderedDocComment") {

  override def fix(using document: SyntacticDocument): Patch = {
    val tokens  = document.tokens.toVector
    val indices = tokens.zipWithIndex.map((token, index) => token.pos.start -> index).toMap
    document.tree
      .collect {
        case definition: Stat.WithMods =>
          unrendered(definition).map { kind =>
            val message =
              s"the doc comment documents a $kind, which Scaladoc does not render; use a plain comment instead"
            definition.pos.start -> message
          }
      }
      .flatten
      .distinct
      .flatMap { case (start, message) =>
        indices.get(start).flatMap(index => attached(tokens, index)).map(token =>
          lint("unrendered-doc-comment", message, token.pos)
        )
      }
      .asPatch
  }

  private def unrendered(definition: Stat.WithMods): Option[String] =
    if (definition.mods.exists(_.is[Mod.Private])) Some("private declaration")
    else if (local(definition)) Some("local definition")
    else None

  // An extension group holds its methods in a term body, so the group's own place decides whether they are members.
  @annotation.tailrec
  private def local(tree: Tree): Boolean = tree.parent match {
    case Some(_: Template | _: Pkg | _: Source) => false
    case Some(body: Term)                       =>
      body.parent match {
        case Some(group: Defn.ExtensionGroup) => local(group)
        case _                                => true
      }
    case Some(other) => local(other)
    case None        => false
  }

  private def attached(tokens: Vector[Token], index: Int): Option[Token] = {
    @annotation.tailrec
    def skip(at: Int): Option[Token] =
      if (at < 0) None
      else
        tokens(at) match {
          case token if token.is[Token.Whitespace] => skip(at - 1)
          case token if documentation(token)       => Some(token)
          case token if token.is[Token.Comment]    => skip(at - 1)
          case _                                   => None
        }
    skip(index - 1)
  }

  private def documentation(token: Token): Boolean =
    token.is[Token.Comment] && token.syntax.startsWith("/**") && token.syntax != "/**/"
}
