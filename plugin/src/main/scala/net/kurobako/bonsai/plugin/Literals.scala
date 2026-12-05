package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Constants
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Contexts.ctx
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*

private object Literals {
  val Checks: Set[Check] = Set(Check.UntypedJson, Check.EmbeddedDocument, Check.BuildOutputPath)

  private val MapLookupNames   = Set("get", "apply", "update", "getOrElse", "contains", "put")
  private val TreeAccessNames  = Set("apply", "update", "add")
  private val UjsonAccessNames = Set("apply", "update")
  private val ObjectBuilders   =
    Set(("ujson.Obj", "apply"), ("io.circe.Json", "obj"), ("io.circe.JsonObject", "apply"))
  private val JsonTreeTypes  = Set("ujson.Value", "ujson.Obj", "io.circe.JsonObject")
  private val JsonValueTypes = Set("ujson.Value", "io.circe.Json")
  private val CursorTypes    = Set("io.circe.ACursor", "io.circe.HCursor")
  private val Escapes        = Set('"', '\\', '/', 'b', 'f', 'n', 'r', 't')
  private val TestSuffixes   = Vector("Suite.scala", "Spec.scala", "Test.scala", "Tests.scala")
  private val TestSegments   = Vector("/src/test/", "/src/it/", "/src/sbt-test/")
  private val TestPrefixes   = Vector("src/test/", "src/it/", "src/sbt-test/")
  private val BuildPath      =
    "(?i)(?:^|/)target/(?:scala-[0-9]|out/|classes(?:/|$)|test-classes(?:/|$)|streams/|jvm-|js-|native-|bg-jobs/)|(?:^|/)\\.bloop/|(?:^|/)out/[^/]+/compile\\.dest/|(?:^|/)build/(?:classes|libs)(?:/|$)".r

  private def isTestSource(path: String): Boolean = {
    val normalized = path.replace('\\', '/')
    TestSegments.exists(normalized.contains) ||
    TestPrefixes.exists(normalized.startsWith) ||
    TestSuffixes.exists(normalized.endsWith)
  }

  private def isBuildOutputPath(raw: String): Boolean =
    raw.nonEmpty && !raw.contains('\n') && BuildPath.findFirstIn(raw.replace('\\', '/')).isDefined

  private def isEmbeddedDocument(raw: String): Boolean =
    raw.contains('\n') && firstContentLine(raw).exists { line =>
      val lower = line.toLowerCase(java.util.Locale.ROOT)
      lower.startsWith("<!doctype ") || lower.startsWith("<!doctype>") ||
      lower.startsWith("<?xml ") || lower.startsWith("<?xml?") ||
      taggedDocument(lower, raw, "<html", "</html>") ||
      taggedDocument(lower, raw, "<svg", "</svg>")
    }

  private def taggedDocument(firstLower: String, raw: String, open: String, close: String): Boolean =
    firstLower.startsWith(open) && tagBoundary(firstLower, open.length) &&
      raw.toLowerCase(java.util.Locale.ROOT).contains(close)

  private def tagBoundary(line: String, index: Int): Boolean =
    index >= line.length || {
      val ch = line.charAt(index)
      ch == '>' || ch == '/' || ch.isWhitespace
    }

  private def firstContentLine(raw: String): Option[String] =
    raw.linesIterator
      .map { line =>
        val trimmed = line.trim
        if (trimmed.startsWith("|")) trimmed.drop(1).trim else trimmed
      }
      .find(_.nonEmpty)

  private def isJsonDocument(raw: String): Boolean = {
    val start = skipWs(raw, 0)
    if (start >= raw.length) false
    else
      raw.charAt(start) match {
        case '{' =>
          val end = parseNonEmptyObject(raw, start)
          end >= 0 && skipWs(raw, end) == raw.length
        case '[' =>
          val end = parseArray(raw, start, requireObject = true)
          end >= 0 && skipWs(raw, end) == raw.length
        case _ => false
      }
  }

  @annotation.tailrec
  private def skipWs(text: String, pos: Int): Int =
    if (pos >= text.length) pos
    else
      text.charAt(pos) match {
        case ' ' | '\t' | '\n' | '\r' => skipWs(text, pos + 1)
        case _                        => pos
      }

  private def parseNonEmptyObject(text: String, start: Int): Int = {
    val first = skipWs(text, start + 1)
    if (first >= text.length || text.charAt(first) == '}') -1
    else parseObjectEntries(text, first)
  }

  private def parseValue(text: String, pos: Int): Int = {
    val here = skipWs(text, pos)
    if (here >= text.length) -1
    else
      text.charAt(here) match {
        case '{'                           => parseObject(text, here)
        case '['                           => parseArray(text, here, requireObject = false)
        case '"'                           => parseString(text, here + 1)
        case 't'                           => expectWord(text, here, "true")
        case 'f'                           => expectWord(text, here, "false")
        case 'n'                           => expectWord(text, here, "null")
        case ch if ch == '-' || ch.isDigit => parseNumber(text, here)
        case _                             => -1
      }
  }

  private def parseObject(text: String, start: Int): Int = {
    val first = skipWs(text, start + 1)
    if (first >= text.length) -1
    else if (text.charAt(first) == '}') first + 1
    else parseObjectEntries(text, first)
  }

  @annotation.tailrec
  private def parseObjectEntries(text: String, pos: Int): Int = {
    val keyStart = skipWs(text, pos)
    if (keyStart >= text.length || text.charAt(keyStart) != '"') -1
    else {
      val keyEnd = parseString(text, keyStart + 1)
      if (keyEnd < 0) -1
      else {
        val colon = skipWs(text, keyEnd)
        if (colon >= text.length || text.charAt(colon) != ':') -1
        else {
          val after = parseValue(text, colon + 1)
          if (after < 0) -1
          else {
            val next = skipWs(text, after)
            if (next >= text.length) -1
            else
              text.charAt(next) match {
                case ',' => parseObjectEntries(text, next + 1)
                case '}' => next + 1
                case _   => -1
              }
          }
        }
      }
    }
  }

  private def parseArray(text: String, start: Int, requireObject: Boolean): Int = {
    val first = skipWs(text, start + 1)
    if (first >= text.length) -1
    else if (text.charAt(first) == ']') if (requireObject) -1 else first + 1
    else parseArrayElements(text, first, requireObject, hasObject = false)
  }

  @annotation.tailrec
  private def parseArrayElements(text: String, pos: Int, requireObject: Boolean, hasObject: Boolean): Int = {
    val here = skipWs(text, pos)
    if (here >= text.length) -1
    else {
      val elemObject = requireObject && !hasObject && text.charAt(here) == '{' && parseNonEmptyObject(text, here) >= 0
      val after      = parseValue(text, here)
      if (after < 0) -1
      else {
        val next = skipWs(text, after)
        if (next >= text.length) -1
        else
          text.charAt(next) match {
            case ',' => parseArrayElements(text, next + 1, requireObject, hasObject || elemObject)
            case ']' => if (!requireObject || hasObject || elemObject) next + 1 else -1
            case _   => -1
          }
      }
    }
  }

  @annotation.tailrec
  private def parseString(text: String, pos: Int): Int =
    if (pos >= text.length) -1
    else {
      val ch = text.charAt(pos)
      if (ch == '"') pos + 1
      else if (ch < 0x20) -1
      else if (ch == '\\') {
        if (pos + 1 >= text.length) -1
        else {
          val esc = text.charAt(pos + 1)
          if (Escapes(esc)) parseString(text, pos + 2)
          else if (esc == 'u' && pos + 5 < text.length && hexDigits(text, pos + 2, 4)) parseString(text, pos + 6)
          else -1
        }
      } else parseString(text, pos + 1)
    }

  @annotation.tailrec
  private def hexDigits(text: String, pos: Int, remaining: Int): Boolean =
    if (remaining == 0) true
    else {
      val ch = text.charAt(pos)
      val ok =
        (ch >= '0' && ch <= '9') ||
          (ch >= 'a' && ch <= 'f') ||
          (ch >= 'A' && ch <= 'F')
      ok && hexDigits(text, pos + 1, remaining - 1)
    }

  private def expectWord(text: String, pos: Int, word: String): Int =
    if (text.regionMatches(pos, word, 0, word.length)) pos + word.length else -1

  private def parseNumber(text: String, start: Int): Int = {
    val signEnd = if (start < text.length && text.charAt(start) == '-') start + 1 else start
    if (signEnd >= text.length) -1
    else {
      val intEnd =
        if (text.charAt(signEnd) == '0') signEnd + 1
        else if (text.charAt(signEnd) >= '1' && text.charAt(signEnd) <= '9') skipDigits(text, signEnd + 1)
        else -1
      if (intEnd < 0) -1
      else {
        val fracEnd =
          if (intEnd < text.length && text.charAt(intEnd) == '.') {
            val digits = skipDigits(text, intEnd + 1)
            if (digits == intEnd + 1) -1 else digits
          } else intEnd
        if (fracEnd < 0) -1
        else if (fracEnd < text.length && (text.charAt(fracEnd) == 'e' || text.charAt(fracEnd) == 'E')) {
          val expSign =
            if (fracEnd + 1 < text.length && (text.charAt(fracEnd + 1) == '+' || text.charAt(fracEnd + 1) == '-'))
              fracEnd + 2
            else fracEnd + 1
          val expEnd = skipDigits(text, expSign)
          if (expEnd == expSign) -1 else expEnd
        } else fracEnd
      }
    }
  }

  @annotation.tailrec
  private def skipDigits(text: String, pos: Int): Int =
    if (pos < text.length && text.charAt(pos) >= '0' && text.charAt(pos) <= '9') skipDigits(text, pos + 1) else pos
}

/** Reports untyped JSON manipulation and JSON document literals, multi-line embedded HTML/XML/SVG document literals,
  * and main-source path literals pointing into build output directories.
  */
private class Literals(checks: Checks)(using Context) {
  private val upickleAvailable: Boolean =
    Classes.named("upickle.Api").exists || Classes.named("upickle.implicits.Readers").exists
  private val circeAvailable: Boolean =
    Classes.named("io.circe.Codec").exists || Classes.named("io.circe.Decoder").exists
  private val derivationAvailable: Boolean = upickleAvailable || circeAvailable

  private def codecHint: String =
    if (upickleAvailable) "define a case class that derives ReadWriter (use @key for external field names)"
    else if (circeAvailable) "define a case class that derives Codec"
    else "define a typed model and a JSON codec"

  def run(tree: tpd.Tree): Unit =
    if (!Literals.isTestSource(ctx.compilationUnit.source.path)) Walker().traverse(tree)

  private class Walker extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = {
      tree match {
        case literal @ tpd.Literal(Constants.Constant(text: String)) if Trees.real(literal) =>
          checkLiteral(literal, text)
        case application: tpd.Apply if derivationAvailable && application.span.exists =>
          checkApplication(application)
        case _ => ()
      }
      traverseChildren(tree)
    }
  }

  private def checkLiteral(tree: tpd.Literal, text: String): Unit =
    if (Literals.isEmbeddedDocument(text))
      checks(
        Check.EmbeddedDocument,
        "multi-line embedded document literal; move it to a resource file",
        tree.srcPos
      )
    else if (Literals.isBuildOutputPath(text))
      checks(
        Check.BuildOutputPath,
        "path literal points into a build output directory; package the asset as a resource instead",
        tree.srcPos
      )
    else if (Literals.isJsonDocument(text))
      checks(
        Check.UntypedJson,
        s"JSON document written as a string literal; $codecHint",
        tree.srcPos
      )

  private def checkApplication(application: tpd.Apply): Unit =
    directSelect(application.fun).filter(_.symbol.exists).foreach { select =>
      val owner    = Calls.qualified(select.symbol.owner)
      val name     = select.symbol.name.toString
      val receiver = select.qualifier.tpe.widenDealias
      if (isJsonObjectBuilder(owner, name))
        firstPairKey(application.args).foreach { key =>
          checks(
            Check.UntypedJson,
            s"untyped JSON object built with literal key \"$key\"; $codecHint",
            application.srcPos
          )
        }
      else if (isJsonFieldAccess(owner, name, receiver))
        application.args.headOption.flatMap(stringKey(_, Map.empty)).foreach { key =>
          checks(
            Check.UntypedJson,
            s"untyped JSON field \"$key\" accessed by string key; $codecHint",
            application.srcPos
          )
        }
    }

  @annotation.tailrec
  private def directSelect(tree: tpd.Tree): Option[tpd.Select] = tree match {
    case select: tpd.Select      => Some(select)
    case tpd.TypeApply(inner, _) => directSelect(inner)
    case _                       => None
  }

  private def isJsonObjectBuilder(owner: String, name: String): Boolean =
    Literals.ObjectBuilders((owner, name))

  private def isJsonFieldAccess(owner: String, name: String, receiver: Type): Boolean = {
    val receiverName = Calls.qualified(receiver.typeSymbol)
    (Literals.JsonTreeTypes(receiverName) && Literals.TreeAccessNames(name)) ||
    (Literals.CursorTypes(receiverName) && name == "downField") ||
    (Literals.MapLookupNames(name) && isJsonMap(receiver)) ||
    (owner == "ujson.Value" && Literals.UjsonAccessNames(name))
  }

  private def isJsonMap(receiver: Type): Boolean = {
    val mapClass = Classes.required("scala.collection.Map")
    receiver.derivesFrom(mapClass) &&
    (receiver.baseType(mapClass).argInfos match {
      case List(key, value) =>
        key.widenDealias.isRef(defn.StringClass) &&
        Literals.JsonValueTypes(Calls.qualified(value.widenDealias.typeSymbol))
      case _ => false
    })
  }

  private def firstPairKey(args: List[tpd.Tree]): Option[String] =
    args.view.flatMap(flattenVarargs).flatMap(pairKey).headOption

  private def flattenVarargs(tree: tpd.Tree): List[tpd.Tree] = Calls.peelInlined(tree) match {
    case tpd.SeqLiteral(elems, _) => elems
    case other                    => List(other)
  }

  private def pairKey(tree: tpd.Tree): Option[String] = {
    val (peeled, env) = unwrapInlined(tree, Map.empty)
    peeled match {
      case apply: tpd.Apply =>
        val head = Calls.spine(apply).function
        val name = head.symbol.name.decode.toString
        if (name == "->")
          Calls.arguments(apply) match {
            case List(left, _) => stringKey(left, env)
            case List(_)       =>
              directSelect(head).map(select => arrowLeft(select.qualifier)).flatMap(stringKey(_, env))
            case _ => None
          }
        else if (Calls.tuple(head.symbol) || isTuple2Ctor(head.symbol))
          Calls.arguments(apply).headOption.flatMap(stringKey(_, env))
        else None
      case _ => None
    }
  }

  @annotation.tailrec
  private def unwrapInlined(tree: tpd.Tree, env: Map[Symbol, tpd.Tree]): (tpd.Tree, Map[Symbol, tpd.Tree]) =
    Calls.peel(tree) match {
      case tpd.Inlined(_, bindings, expansion) =>
        val bound = bindings.collect { case definition: tpd.ValDef => definition.symbol -> definition.rhs }
        unwrapInlined(expansion, env ++ bound)
      case other => (other, env)
    }

  private def isTuple2Ctor(symbol: Symbol): Boolean =
    symbol.exists && symbol.isConstructor && symbol.owner.fullName.toString == "scala.Tuple2"

  private def arrowLeft(tree: tpd.Tree): tpd.Tree = Calls.peel(tree) match {
    case tpd.Apply(fun, List(left)) if fun.symbol.name.toString == "ArrowAssoc" => left
    case other                                                                  => other
  }

  @annotation.tailrec
  private def stringKey(tree: tpd.Tree, env: Map[Symbol, tpd.Tree]): Option[String] =
    Calls.unconverted(tree) match {
      case tpd.Literal(Constants.Constant(key: String))   => Some(key)
      case ident: tpd.Ident if env.contains(ident.symbol) =>
        stringKey(env(ident.symbol), env - ident.symbol)
      case tpd.Apply(fun, List(arg))
          if fun.symbol.name.toString == "StringSelector" ||
            (fun.symbol.isConstructor && fun.symbol.owner.name.toString == "StringSelector") =>
        stringKey(arg, env)
      case _ => None
    }
}
