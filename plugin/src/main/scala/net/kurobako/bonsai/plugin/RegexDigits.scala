package net.kurobako.bonsai.plugin

private object RegexDigits {
  private val MaxCap     = 19
  private val Empty      = Bounds(0, 0)
  private val Digit      = Bounds(1, 1)
  private val Anchors    = Set('b', 'B', 'A', 'G', 'Z', 'z')
  private val Whitespace = Set(' ', '\t', '\n', '\r', '\f', '\u000B')
  private val FlagChars  = Set('i', 'd', 'm', 's', 'u', 'x', 'U', '-')

  private case class Bounds(min: Int, max: Int) {
    def concat(other: Bounds): Bounds =
      Bounds(clamp(min.toLong + other.min), clamp(max.toLong + other.max))

    def alt(other: Bounds): Bounds =
      Bounds(math.min(min, other.min), math.max(max, other.max))

    def repeat(low: Int, high: Option[Int]): Option[Bounds] =
      high.map(limit => Bounds(clamp(min.toLong * low), clamp(max.toLong * limit)))
  }

  private def clamp(value: Long): Int = if (value >= MaxCap) MaxCap else value.toInt

  private case class State(
      pos: Int = 0,
      nextGroup: Int = 1,
      unicodeClass: Boolean = false,
      comments: Boolean = false,
      valid: Boolean = true,
      groups: Map[Int, Option[Bounds]] = Map.empty,
      optional: Set[Int] = Set.empty
  ) {
    def markOptionalFrom(start: Int): State = copy(optional = optional ++ (start until nextGroup))
  }

  def bounded(pattern: String, group: Int, maxDigits: Int): Boolean = {
    val (parsed, _) = parseAlternation(pattern, State(), required = true)
    val done        = skipTrivia(pattern, parsed)
    done.valid && done.pos == pattern.length && !done.optional(group) &&
    done.groups.get(group).flatten.exists(bounds => bounds.min >= 1 && bounds.max <= maxDigits)
  }

  @annotation.tailrec
  private def skipTrivia(pattern: String, state: State): State =
    if (!state.comments || state.pos >= pattern.length) state
    else {
      val ch = pattern.charAt(state.pos)
      if (Whitespace(ch)) skipTrivia(pattern, state.copy(pos = state.pos + 1))
      else if (ch == '#') {
        val end = nextLineEnd(pattern, state.pos + 1)
        skipTrivia(pattern, state.copy(pos = end))
      } else state
    }

  @annotation.tailrec
  private def nextLineEnd(pattern: String, index: Int): Int =
    if (index >= pattern.length || pattern.charAt(index) == '\n' || pattern.charAt(index) == '\r') index
    else nextLineEnd(pattern, index + 1)

  private def parseAlternation(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) = {
    val start          = state.nextGroup
    val (after, first) = parseSequence(pattern, state, required)
    val next           = skipTrivia(pattern, after)
    if (next.pos >= pattern.length || pattern.charAt(next.pos) != '|') (next, first)
    else parseBranches(pattern, next.markOptionalFrom(start), first)
  }

  @annotation.tailrec
  private def parseBranches(
      pattern: String,
      state: State,
      combined: Option[Bounds]
  ): (State, Option[Bounds]) =
    if (state.pos >= pattern.length || pattern.charAt(state.pos) != '|') (state, combined)
    else {
      val (after, branch) = parseSequence(pattern, state.copy(pos = state.pos + 1), required = false)
      val merged          = for {
        left  <- combined
        right <- branch
      } yield left.alt(right)
      parseBranches(pattern, skipTrivia(pattern, after), merged)
    }

  @annotation.tailrec
  private def parseSequence(
      pattern: String,
      state: State,
      required: Boolean,
      acc: Option[Bounds] = Some(Empty)
  ): (State, Option[Bounds]) = {
    val here = skipTrivia(pattern, state)
    if (here.pos >= pattern.length) (here, acc)
    else {
      val ch = pattern.charAt(here.pos)
      if (ch == ')' || ch == '|') (here, acc)
      else {
        val (after, atom) = parseQuantified(pattern, here, required)
        val merged        = for {
          left  <- acc
          right <- atom
        } yield left.concat(right)
        parseSequence(pattern, after, required, merged)
      }
    }
  }

  private def parseQuantified(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) = {
    val start         = state.nextGroup
    val (after, atom) = parseAtom(pattern, state, required)
    val here          = skipTrivia(pattern, after)
    if (here.pos >= pattern.length) (here, atom)
    else
      pattern.charAt(here.pos) match {
        case '?' =>
          val next = consumeModifier(pattern, here.copy(pos = here.pos + 1)).markOptionalFrom(start)
          (next, atom.map(bounds => Bounds(0, bounds.max)))
        case '*' =>
          (consumeModifier(pattern, here.copy(pos = here.pos + 1)).markOptionalFrom(start), None)
        case '+' =>
          (consumeModifier(pattern, here.copy(pos = here.pos + 1)), None)
        case '{' =>
          parseBraced(pattern, here.pos) match {
            case Some((endPos, low, high)) =>
              val stepped = consumeModifier(pattern, here.copy(pos = endPos))
              val marked  = if (low == 0) stepped.markOptionalFrom(start) else stepped
              (marked, atom.flatMap(_.repeat(low, high)))
            case None => (here, atom)
          }
        case _ => (here, atom)
      }
  }

  private def consumeModifier(pattern: String, state: State): State = {
    val here = skipTrivia(pattern, state)
    if (here.pos < pattern.length && (pattern.charAt(here.pos) == '?' || pattern.charAt(here.pos) == '+'))
      here.copy(pos = here.pos + 1)
    else here
  }

  @annotation.tailrec
  private def readDigits(pattern: String, index: Int, value: Long): (Int, Long) =
    if (index < pattern.length && pattern.charAt(index) >= '0' && pattern.charAt(index) <= '9') {
      val next = if (value < 1_000_000L) value * 10 + (pattern.charAt(index) - '0') else value
      readDigits(pattern, index + 1, next)
    } else (index, value)

  private def parseBraced(pattern: String, start: Int): Option[(Int, Int, Option[Int])] = {
    val (afterLow, lowVal) = readDigits(pattern, start + 1, 0L)
    if (afterLow == start + 1 || afterLow >= pattern.length) None
    else {
      val low = lowVal.toInt
      pattern.charAt(afterLow) match {
        case '}' => Some((afterLow + 1, low, Some(low)))
        case ',' =>
          val next = afterLow + 1
          if (next < pattern.length && pattern.charAt(next) == '}') Some((next + 1, low, None))
          else {
            val (afterHigh, highVal) = readDigits(pattern, next, 0L)
            val high                 = highVal.toInt
            Option.when(afterHigh > next && afterHigh < pattern.length && pattern.charAt(afterHigh) == '}' &&
              high >= low)(
              (afterHigh + 1, low, Some(high))
            )
          }
        case _ => None
      }
    }
  }

  private def parseAtom(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) =
    pattern.charAt(state.pos) match {
      case '('             => parseGroup(pattern, state, required)
      case '['             => parseCharClass(pattern, state)
      case '\\'            => parseEscape(pattern, state)
      case '^' | '$'       => (state.copy(pos = state.pos + 1), Some(Empty))
      case '?' | '*' | '+' => (state.copy(pos = state.pos + 1, valid = false), None)
      case ch              => (state.copy(pos = state.pos + 1), Option.when(ch >= '0' && ch <= '9')(Digit))
    }

  private def expectChar(pattern: String, state: State, marker: Char): State =
    if (state.pos < pattern.length && pattern.charAt(state.pos) == marker) state.copy(pos = state.pos + 1)
    else state.copy(valid = false)

  private def expectClose(pattern: String, state: State): State =
    expectChar(pattern, skipTrivia(pattern, state), ')')

  private def parseCapturing(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) = {
    val id      = state.nextGroup
    val entered = state.copy(
      nextGroup = id + 1,
      optional = if (required) state.optional else state.optional + id
    )
    val (after, body) = parseAlternation(pattern, entered, required)
    val closed        = expectClose(pattern, after)
    (closed.copy(groups = closed.groups.updated(id, body)), body)
  }

  private def parseGroup(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) = {
    val at = state.pos + 1
    if (at >= pattern.length) (state.copy(pos = at, valid = false), None)
    else if (pattern.charAt(at) != '?') parseCapturing(pattern, state.copy(pos = at), required)
    else {
      val kindPos = at + 1
      if (kindPos >= pattern.length) (state.copy(pos = kindPos, valid = false), None)
      else
        pattern.charAt(kindPos) match {
          case ':' | '>' =>
            val (after, body) = parseAlternation(pattern, state.copy(pos = kindPos + 1), required)
            (expectClose(pattern, after), body)
          case '=' | '!' =>
            val (after, _) = parseAlternation(pattern, state.copy(pos = kindPos + 1), required = false)
            (expectClose(pattern, after), Some(Empty))
          case '#' =>
            val end = pattern.indexOf(')', kindPos + 1)
            if (end >= 0) (state.copy(pos = end + 1), Some(Empty))
            else (state.copy(pos = pattern.length, valid = false), Some(Empty))
          case '<' => parseAngleGroup(pattern, state.copy(pos = kindPos + 1), required)
          case _   => parseFlagGroup(pattern, state.copy(pos = kindPos), required)
        }
    }
  }

  private def parseAngleGroup(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) =
    if (state.pos < pattern.length && (pattern.charAt(state.pos) == '=' || pattern.charAt(state.pos) == '!')) {
      val (after, _) = parseAlternation(pattern, state.copy(pos = state.pos + 1), required = false)
      (expectClose(pattern, after), Some(Empty))
    } else {
      val close = pattern.indexOf('>', state.pos)
      if (close <= state.pos) (state.copy(valid = false), None)
      else parseCapturing(pattern, state.copy(pos = close + 1), required)
    }

  private def parseFlagGroup(pattern: String, state: State, required: Boolean): (State, Option[Bounds]) = {
    val (after, newUnicode, newComments) =
      readFlags(pattern, state.pos, state.unicodeClass, state.comments, enabling = true)
    if (after < pattern.length && pattern.charAt(after) == ')')
      (state.copy(pos = after + 1, unicodeClass = newUnicode, comments = newComments), Some(Empty))
    else if (after > state.pos && after < pattern.length && pattern.charAt(after) == ':') {
      val scoped       = state.copy(pos = after + 1, unicodeClass = newUnicode, comments = newComments)
      val (done, body) = parseAlternation(pattern, scoped, required)
      val restored     = done.copy(unicodeClass = state.unicodeClass, comments = state.comments)
      (expectClose(pattern, restored), body)
    } else (state.copy(pos = after, valid = false), None)
  }

  @annotation.tailrec
  private def readFlags(
      pattern: String,
      index: Int,
      unicode: Boolean,
      comments: Boolean,
      enabling: Boolean
  ): (Int, Boolean, Boolean) =
    if (index < pattern.length && FlagChars(pattern.charAt(index)))
      pattern.charAt(index) match {
        case '-' => readFlags(pattern, index + 1, unicode, comments, enabling = false)
        case 'U' => readFlags(pattern, index + 1, unicode = enabling, comments, enabling)
        case 'x' => readFlags(pattern, index + 1, unicode, comments = enabling, enabling)
        case _   => readFlags(pattern, index + 1, unicode, comments, enabling)
      }
    else (index, unicode, comments)

  private def consumeUntil(pattern: String, state: State, marker: Char): State = {
    val close = pattern.indexOf(marker, state.pos)
    if (close >= 0) state.copy(pos = close + 1)
    else state.copy(pos = pattern.length, valid = false)
  }

  @annotation.tailrec
  private def consumeOctal(pattern: String, index: Int, remaining: Int): Int =
    if (remaining > 0 && index < pattern.length && pattern.charAt(index) >= '0' && pattern.charAt(index) <= '7')
      consumeOctal(pattern, index + 1, remaining - 1)
    else index

  private def consumeDelimited(pattern: String, state: State, open: Char, close: Char): State = {
    val next = state.pos + 1
    if (next < pattern.length && pattern.charAt(next) == open)
      consumeUntil(pattern, state.copy(pos = next + 1), close)
    else state.copy(pos = next)
  }

  private def consumeCommonEscape(pattern: String, state: State, kind: Char): Option[State] = kind match {
    case 'Q' =>
      val close = pattern.indexOf("\\E", state.pos + 1)
      Some(state.copy(pos = if (close >= 0) close + 2 else pattern.length))
    case 'p' | 'P' => Some(consumeDelimited(pattern, state, '{', '}'))
    case 'x'       =>
      val next = state.pos + 1
      Some(
        if (next < pattern.length && pattern.charAt(next) == '{') consumeUntil(pattern, state.copy(pos = next + 1), '}')
        else state.copy(pos = math.min(pattern.length, next + 2))
      )
    case 'u' => Some(state.copy(pos = math.min(pattern.length, state.pos + 5)))
    case 'c' => Some(state.copy(pos = math.min(pattern.length, state.pos + 2)))
    case '0' => Some(state.copy(pos = consumeOctal(pattern, state.pos + 1, 3)))
    case _   => None
  }

  private def parseEscape(pattern: String, state: State): (State, Option[Bounds]) = {
    val at = state.pos + 1
    if (at >= pattern.length) (state.copy(pos = at, valid = false), None)
    else {
      val kind = pattern.charAt(at)
      val here = state.copy(pos = at)
      if (kind == 'd') (here.copy(pos = at + 1), Option.unless(state.unicodeClass)(Digit))
      else if (Anchors(kind)) (here.copy(pos = at + 1), Some(Empty))
      else if (kind == 'k') (consumeDelimited(pattern, here, '<', '>'), None)
      else
        consumeCommonEscape(pattern, here, kind) match {
          case Some(next) => (next, None)
          case None       => (here.copy(pos = at + 1), None)
        }
    }
  }

  private def parseClassEscape(pattern: String, state: State): (State, Boolean) = {
    val at = state.pos + 1
    if (at >= pattern.length) (state.copy(pos = at, valid = false), false)
    else {
      val kind = pattern.charAt(at)
      val here = state.copy(pos = at)
      if (kind == 'd') (here.copy(pos = at + 1), !state.unicodeClass)
      else
        consumeCommonEscape(pattern, here, kind) match {
          case Some(next) => (next, false)
          case None       => (here.copy(pos = at + 1), false)
        }
    }
  }

  private def parseCharClass(pattern: String, state: State): (State, Option[Bounds]) = {
    val start          = state.copy(pos = state.pos + 1)
    val (afterNeg, d1) =
      if (start.pos < pattern.length && pattern.charAt(start.pos) == '^') (start.copy(pos = start.pos + 1), false)
      else (start, true)
    val (afterLead, d2, hasLead) =
      if (afterNeg.pos < pattern.length && pattern.charAt(afterNeg.pos) == ']')
        (afterNeg.copy(pos = afterNeg.pos + 1), false, true)
      else (afterNeg, d1, false)
    val (afterBody, digitsOnly, hasItem) = scanCharClass(pattern, afterLead, d2, hasLead)
    val closed                           = expectChar(pattern, afterBody, ']')
    (closed, Option.when(digitsOnly && hasItem)(Digit))
  }

  @annotation.tailrec
  private def scanCharClass(
      pattern: String,
      state: State,
      digitsOnly: Boolean,
      hasItem: Boolean
  ): (State, Boolean, Boolean) =
    if (state.pos >= pattern.length || pattern.charAt(state.pos) == ']') (state, digitsOnly, hasItem)
    else {
      val ch = pattern.charAt(state.pos)
      if (ch == '[') {
        val (next, _) = parseCharClass(pattern, state)
        scanCharClass(pattern, next, digitsOnly = false, hasItem = true)
      } else if (ch == '&' && state.pos + 1 < pattern.length && pattern.charAt(state.pos + 1) == '&')
        scanCharClass(pattern, state.copy(pos = state.pos + 2), digitsOnly = false, hasItem)
      else if (ch == '\\') {
        val (next, isDigit) = parseClassEscape(pattern, state)
        scanCharClass(pattern, next, digitsOnly && isDigit, hasItem = true)
      } else {
        val afterCh = state.pos + 1
        if (afterCh + 1 < pattern.length && pattern.charAt(afterCh) == '-' && pattern.charAt(afterCh + 1) != ']') {
          val endPos = afterCh + 1
          pattern.charAt(endPos) match {
            case '\\' =>
              val (next, _) = parseClassEscape(pattern, state.copy(pos = endPos))
              scanCharClass(pattern, next, digitsOnly = false, hasItem = true)
            case '[' =>
              val (next, _) = parseCharClass(pattern, state.copy(pos = endPos))
              scanCharClass(pattern, next, digitsOnly = false, hasItem = true)
            case end =>
              val digitRange = ch >= '0' && ch <= end && end <= '9'
              scanCharClass(pattern, state.copy(pos = endPos + 1), digitsOnly && digitRange, hasItem = true)
          }
        } else scanCharClass(pattern, state.copy(pos = afterCh), digitsOnly && ch >= '0' && ch <= '9', hasItem = true)
      }
    }
}
