package net.kurobako.bonsai.scalafix

import scala.meta.*
import scala.meta.tokens.Token
import scalafix.lint.LintSeverity
import scalafix.v1.*

/** Comments worded for the moment they were written, such as `not ... yet`, `for now`, `at the moment`, `currently`,
  * and `these days`. They go stale without a change to the code beside them; a comment says what the code does and why.
  * Comments with a `TODO`, `FIXME`, or `XXX` marker are left alone, since a marker is where a time-bound note belongs,
  * as are scalafix and scala-cli `using` directives and wordings that mean something else, such as
  * `at the moment the lock is released`, `the currently selected item`, and `a file not yet in that mode`, where
  * `not yet` describes the thing named just before it. `No longer` and `anymore` are left out, since they describe a
  * change of state at run time as often as a change of the code. Reports at warning severity.
  */
class TimeRelativeComments extends SyntacticRule("TimeRelativeComments") {
  private val Determiners = "a|an|any|each|every|the|those|these|all|some|no"
  private val Auxiliaries = "is|are|was|were|does|do|did|has|have|had|can|could|will|would|should|may|might|must"
  private val Described   = s"\\b(?:$Determiners)\\s{1,3}(?!(?:$Auxiliaries)\\b)[\\w-]{1,30}[\\s*]{1,12}"
  private val Patterns    = List(
    s"(?<!$Described)\\bnot[\\s*]+yet\\b",
    "(?:\\bnot\\b(?![\\s*]+yet\\b)|n't\\b)[^.;:!?]{0,40}\\byet\\b",
    "\\bfor\\s+now\\b",
    "\\bat\\s+the\\s+moment\\b(?!\\s+(?:of|when|that|which|where|the|a|an|each|every|all|any)\\b)",
    "\\b(?:is|are|was|were|does|do)(?:\\s+not|n't)?\\s+currently\\b",
    "(?:^|[.!?]\\s+|//\\s*|/\\*+\\s*)currently\\b",
    "\\bcurrently\\s+(?:unsupported|unused|disabled|ignored|only|not|no)\\b",
    "\\bthese\\s+days\\b"
  ).map(ToolingComments.compile(_))
  private val Marked = ToolingComments.compile("\\b(?:TODO|FIXME|XXX)\\b")

  override def fix(using document: SyntacticDocument): Patch = document.tokens.collect {
    case comment: Token.Comment
        if ToolingComments.Directive.findFirstIn(comment.syntax).isEmpty && !Marked.matcher(comment.syntax).find() &&
          Patterns.exists(_.matcher(comment.syntax).find()) =>
      lint(
        "time-relative-comment",
        "the comment states a point in time that the code outlives; say what the code does and why",
        comment.pos,
        severity = LintSeverity.Warning
      )
  }.asPatch
}
