package net.kurobako.bonsai.scalafix

import scala.meta.*
import scala.meta.tokens.Token
import scalafix.v1.*

/** Doc comments on a private declaration or a local definition, which Scaladoc does not render, so the comment says
  * nothing to a reader of the API. A plain comment says the same where the code is read, so each comment standing alone
  * on its line is rewritten into line comments, and one with code beside it keeps the lint alone.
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
            definition -> message
          }
      }
      .flatten
      .distinctBy(_._1.pos.start)
      .flatMap { case (definition, message) =>
        indices.get(definition.pos.start).flatMap(index => attached(tokens, index)).map { docIndex =>
          rewritten(document, tokens, definition, docIndex).getOrElse(Patch.empty) +
            lint("unrendered-doc-comment", message, definition.pos)
        }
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

  private def attached(tokens: Vector[Token], index: Int): Option[Int] = {
    @annotation.tailrec
    def skip(at: Int): Option[Int] =
      if (at < 0) None
      else
        tokens(at) match {
          case token if token.is[Token.Whitespace] => skip(at - 1)
          case token if documentation(token)       => Some(at)
          case token if token.is[Token.Comment]    => skip(at - 1)
          case _                                   => None
        }
    skip(index - 1)
  }

  private def documentation(token: Token): Boolean =
    token.is[Token.Comment] && token.syntax.startsWith("/**") && token.syntax != "/**/"

  /** The rewrite of the doc comment at `index`, when the comment stands on its own line and the declaration follows on
    * that line or a later one. A comment with code or another comment beside it would take the code with it, so it
    * keeps only the lint.
    */
  private def rewritten(
      document: SyntacticDocument,
      tokens: Vector[Token],
      definition: Stat.WithMods,
      index: Int
  ): Option[Patch] = {
    val indent = indentation(document.input.text, definition.pos.start)
    for {
      leading  <- leading(tokens, index)
      trailing <- trailing(tokens, index, definition, indent)
      comment  <- comment(tokens(index), indent)
    } yield Patch.removeTokens(leading ++ trailing._1) + Patch.replaceToken(tokens(index), comment + trailing._2)
  }

  private def leading(tokens: Vector[Token], index: Int): Option[List[Token]] = {
    val spaces = tokens.take(index).reverse.takeWhile(_.is[Token.HSpace]).toList
    val before = index - spaces.size - 1
    Option.when(before < 0 || tokens(before).is[Token.AtEOL] || tokens(before).is[Token.BOF])(spaces.reverse)
  }

  private def trailing(
      tokens: Vector[Token],
      index: Int,
      definition: Stat.WithMods,
      indent: String
  ): Option[(List[Token], String)] = {
    val spaces = tokens.drop(index + 1).takeWhile(_.is[Token.HSpace]).toList
    tokens.lift(index + 1 + spaces.size).flatMap {
      case token if token.is[Token.AtEOL] || token.is[Token.EOF] => Some((spaces, ""))
      case token if token.pos.start == definition.pos.start      => Some((spaces, "\n" + indent))
      case _                                                     => None
    }
  }

  private def comment(token: Token, indent: String): Option[String] = {
    val inner = token.syntax.stripPrefix("/**").stripSuffix("*/")
    val lines = inner.split("\n", -1).toVector.map(_.stripSuffix("\r")).zipWithIndex.map {
      case (line, 0) => line.stripTrailing.dropWhile(space)
      case (line, _) => line.stripTrailing.dropWhile(space).stripPrefix("*").stripPrefix(" ")
    }
    val text = lines.dropWhile(_.isEmpty).reverse.dropWhile(_.isEmpty).reverse
    Option.when(text.nonEmpty)(indent +
      text.map(line => if (line.isEmpty) "//" else s"// $line").mkString("\n" + indent))
  }

  private def space(character: Char): Boolean = character == ' ' || character == '\t'

  private def indentation(text: String, offset: Int): String = {
    val start = text.lastIndexOf('\n', offset - 1) + 1
    text.slice(start, offset).takeWhile(space)
  }
}
