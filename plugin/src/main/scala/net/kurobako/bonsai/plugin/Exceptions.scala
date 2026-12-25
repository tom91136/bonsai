package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Constants
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.rewrites.Rewrites.ActionPatch
import net.kurobako.bonsai.effects.*
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Exceptions {
  val Checks: Set[Check] = Set(
    Check.BroadCatch,
    Check.ConflatedFailure,
    Check.DiscardedCause,
    Check.DiscardedEffectError,
    Check.LocalThrow,
    Check.PartialInTry,
    Check.RedundantTry,
    Check.SwallowedFailure,
    Check.ThrowInDefault,
    Check.ThrowingHelper
  )

  private val FailureKeeping = Set("toOption", "toEither", "map", "flatMap", "filter")

  private val MatchProducers  = Set("findFirstMatchIn", "findPrefixMatchOf", "findAllMatchIn")
  private val MatchPreservers = Set("filter", "filterNot", "withFilter")
  private val MatchConsumers  = Set(
    "map",
    "flatMap",
    "foreach",
    "filter",
    "filterNot",
    "withFilter",
    "find",
    "exists",
    "forall",
    "fold",
    "foldLeft",
    "foldRight",
    "collect"
  )
}

// Exceptions used for control flow where a result type can carry the failure: throws a surrounding handler turns into
// a result, throws standing in for an Option or Either's absent value, helpers that throw only for their callers'
// handlers, partial calls inside handlers, catch-alls around calls with a documented exception, and handlers that drop
// the exception an error value has a place for, and effects whose error is dropped for a unit.
private class Exceptions(
    checks: Checks,
    partials: Map[String, Partials.Partial],
    throwing: ThrowingTable
)(using Context)
    extends tpd.TreeTraverser {

  // A region whose exceptions `cases` handle, or the non-fatal ones when `tried` it is the argument of `Try`.
  private class Handler(val cases: List[tpd.CaseDef], val tried: Option[tpd.Tree] = None) {
    val partial: mutable.ArrayBuffer[tpd.Select]                         = mutable.ArrayBuffer.empty
    val boundary: mutable.ArrayBuffer[(tpd.Tree, List[String], Boolean)] = mutable.ArrayBuffer.empty
    val sharers: mutable.Set[Type]                                       = mutable.Set.empty
  }

  // The handlers around the current tree, innermost first, and the result type of the enclosing function; a named
  // method, class or a function not run at once starts afresh.
  private val handlers   = mutable.Stack(List.empty[Handler])
  private val results    = mutable.Stack(Option.empty[Type])
  private val finalizing = mutable.Stack(false)
  private val reported   = mutable.Set.empty[tpd.Tree]
  private val quiet      = mutable.Set.empty[tpd.Tree]
  private val conflating = mutable.Set.empty[tpd.Tree]
  // reported after the traversal, once every check with a better remedy has had its say
  private val swallows = mutable.ListBuffer.empty[(tpd.Tree, tpd.Tree)]

  private val helpers  = mutable.Map.empty[Symbol, (tpd.DefDef, Set[Type])]
  private val calls    = mutable.Map.empty[Symbol, mutable.ArrayBuffer[(Set[Type], List[Handler])]]
  private val bodies   = mutable.Map.empty[Symbol, tpd.DefDef]
  private val escaping = mutable.Map.empty[Symbol, Set[Type]]
  private val bindings = mutable.Map.empty[Symbol, tpd.Tree]
  private val matches  = mutable.Map.empty[Symbol, String]

  private val NoSuchElement = Classes.required("java.util.NoSuchElementException").typeRef
  private val NumberFormat  = Classes.required("java.lang.NumberFormatException").typeRef
  private val FutureClass   = Classes.required("scala.concurrent.Future")
  private val PartialClass  = Classes.required("scala.PartialFunction")

  def run(tree: tpd.Tree): Unit = {
    tree.foreachSubTree {
      case definition: tpd.DefDef if !definition.symbol.isAnonymousFunction => bodies(definition.symbol) = definition
      case value: tpd.ValDef if !value.rhs.isEmpty && immutableBinding(value.symbol) =>
        bindings(value.symbol) = value.rhs
      case _ => ()
    }
    throwingHelpers(tree)
    traverse(tree)
    swallows.foreach((site, call) =>
      if (!quiet(call) && !conflating(call))
        checks(
          Check.SwallowedFailure,
          "the failure of this Try is replaced without being read; keep it in the result, or log it with its cause",
          site.srcPos
        )
    )
    calls.foreach { (helper, sites) =>
      helpers.get(helper).filter(_ =>
        sites.nonEmpty && sites.forall((types, around) => covered(types, around)) &&
          !sites.forall((types, around) => shared(types, around))
      ).foreach((definition, types) =>
        checks(
          Check.ThrowingHelper,
          s"${helper.name} throws ${types.map(_.classSymbol.name).toList.sortBy(_.toString).mkString(", ")} only for " +
            "the handlers around its calls to turn into a result; return the failure in its result instead",
          definition.namePos
        )
      )
    }
  }

  override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
    case definition: tpd.DefDef                => within(Some(definition.tpt.tpe))(traverseChildren(tree))
    case _: tpd.TypeDef                        => within(None)(traverseChildren(tree))
    case tpd.Try(expression, cases, finalizer) =>
      val handler = Handler(cases)
      region(handler)(traverse(expression))
      finish(handler, tree)
      cases.foreach(traverse(_))
      traverse(finalizer)
    case application @ tpd.Apply(function, List(argument))
        if Calls.qualified(function.symbol) == "scala.util.Try.apply" =>
      val handler = Handler(Nil, tried = Some(argument))
      region(handler)(traverse(argument))
      finish(handler, application)
    case application @ tpd.Apply(function, arguments) if arguments.exists(handling(application, _).isDefined) =>
      swallowed(application)
      val (lambda, rest) = arguments.partition(handling(application, _).isDefined)
      val handler        = Handler(lambda.flatMap(handling(application, _)).flatten)
      // The earlier argument lists hold what the handler protects, even when they take it by name.
      region(handler) {
        function match {
          case tpd.Apply(inner, protectedArguments) =>
            traverse(inner)
            protectedArguments.foreach(traverse(_))
          case other => traverse(other)
        }
        rest.foreach(traverse(_))
      }
      finish(handler, application)
      lambda.foreach(traverse(_))
    case thrown @ tpd.Apply(function, List(exception)) if function.symbol == defn.throwMethod =>
      local(thrown, exception.tpe.widen)
      traverseChildren(tree)
    case application @ tpd.Apply(function, arguments) =>
      redundant(application)
      conflated(application)
      default(application)
      swallowed(application)
      defaulted(application)
      bindMatchLambda(function, arguments)
      traverse(function)
      val parameters = Trees.parameters(application)
      val releaseAt  = finalizerIndex(application)
      arguments.zipWithIndex.foreach { (argument, index) =>
        def visit(): Unit =
          if (Calls.lambda(argument).isDefined || parameters.lift(index).exists(Trees.byName(_))) {
            if (Trees.eager(function))
              Calls.lambda(argument).fold(traverse(argument))(definition => traverse(definition.rhs))
            else within(Calls.lambda(argument).map(_.tpt.tpe))(traverse(argument))
          } else traverse(argument)
        if (releaseAt.contains(index)) inFinalizer(visit()) else visit()
      }
    case matched @ tpd.Match(selector, cases) =>
      bindMatchCases(selector, cases)
      traverseChildren(matched)
    case select: tpd.Select =>
      redundant(select)
      voided(select)
      partialCall(select)
      helperCall(select.symbol)
      throwsCall(select)
      traverseChildren(tree)
    case reference: tpd.Ident =>
      helperCall(reference.symbol)
      throwsCall(reference)
    case _ => traverseChildren(tree)
  }

  private def inFinalizer(body: => Unit): Unit = {
    finalizing.push(true)
    try body
    finally finalizing.pop(): Unit
  }

  private val Finalizers     = Set("guarantee", "guaranteeCase", "onFinalize", "onFinalizeCase", "onCancel")
  private val ResourceMakers = Set("make", "makeCase", "makeFull")

  private def finalizerIndex(application: tpd.Apply)(using Context): Option[Int] = {
    val method = application.symbol
    val name   = method.name.toString
    if (!cats(method) && !fs2(method)) None
    else if (Finalizers(name)) {
      // the finaliser follows the effect it guards, as in `guarantee(fa, finaliser)`
      val explicit = Calls.termClauses(method).filterNot(_.head.isOneOf(Flags.GivenOrImplicit))
      Option.when(explicit.lastOption.contains(Trees.parameters(application)))(application.args.size - 1)
    } else if (
      ResourceMakers(name) && Calls.qualified(method.owner).contains("Resource") ||
      name.startsWith("bracket") && Calls.qualified(method.owner) == "fs2.Stream"
    ) {
      if (application.args.size == 2) Some(1)
      else if (application.args.size == 1 && application.fun.isInstanceOf[tpd.Apply]) Some(0)
      else None
    } else None
  }

  private def fs2(symbol: Symbol)(using Context): Boolean = symbol.exists &&
    Calls.qualified(symbol).startsWith("fs2.")

  private def within(result: Option[Type])(body: => Unit): Unit = {
    handlers.push(Nil)
    results.push(result)
    try body
    finally {
      handlers.pop()
      results.pop(): Unit
    }
  }

  private def region(handler: Handler)(body: => Unit): Unit = {
    handlers.push(handler :: handlers.top)
    try body
    finally handlers.pop(): Unit
  }

  // A value receiver is evaluated before the call, so a handler passed to the call does not cover it.
  private def valueReceiver(application: tpd.Apply)(using Context): Boolean =
    Calls.selected(application.fun).exists(select => Trees.optional(Calls.unconverted(select.qualifier).tpe.widen))

  // A handler argument: a function of a Throwable, written as cases.
  private def handling(application: tpd.Apply, argument: tpd.Tree)(using Context): Option[List[tpd.CaseDef]] =
    Option.unless(valueReceiver(application))(argument).flatMap(Calls.lambda(_)).filter(definition =>
      argument.tpe.widen.derivesFrom(PartialClass) ||
        definition.termParamss.flatten.headOption.exists(_.tpt.tpe.widen =:= defn.ThrowableType)
    ).flatMap(_.rhs match {
      case tpd.Match(_, cases) => Some(cases)
      case _                   => None
    })

  // Whether a type carries failure as a value: Option, Either, Try or Future, or an effect producing one.
  private def channel(tpe: Type)(using Context): Boolean = {
    val result = tpe.widenDealias.finalResultType
    Trees.optional(result) || result.derivesFrom(FutureClass) || result.argInfos.lastOption.exists(channel(_))
  }

  @annotation.tailrec
  private def wildcard(pattern: tpd.Tree): Boolean = pattern match {
    case tpd.Ident(name)   => name == nme.WILDCARD
    case tpd.Bind(_, body) => wildcard(body)
    case _                 => false
  }

  @annotation.tailrec
  private def nonFatal(pattern: tpd.Tree)(using Context): Boolean = pattern match {
    case tpd.UnApply(function, _, _) =>
      function.symbol.owner.fullName.toString.startsWith("scala.util.control.NonFatal")
    case tpd.Bind(_, body) => nonFatal(body)
    case _                 => false
  }

  private def catchAll(clause: tpd.CaseDef)(using Context): Boolean = clause.guard.isEmpty && {
    @annotation.tailrec
    def all(pattern: tpd.Tree): Boolean = pattern match {
      case tpd.Typed(_, tpt) =>
        tpt.tpe =:= defn.ThrowableType || tpt.tpe.classSymbol == defn.ExceptionClass
      case tpd.Bind(_, body) => all(body)
      case other             => wildcard(other) || nonFatal(other)
    }
    all(clause.pat)
  }

  private def covers(clause: tpd.CaseDef, thrown: Type)(using Context): Boolean = clause.guard.isEmpty && {
    def matches(pattern: tpd.Tree): Boolean = pattern match {
      case tpd.Typed(_, tpt)             => thrown <:< tpt.tpe
      case tpd.Bind(_, body)             => matches(body)
      case tpd.Alternative(alternatives) => alternatives.exists(matches(_))
      case other if nonFatal(other)      => thrown.derivesFrom(defn.ExceptionClass)
      case unapply: tpd.UnApply          => unapply.fun.tpe.widen.firstParamTypes.headOption.exists(thrown <:< _)
      case other                         => wildcard(other)
    }
    matches(clause.pat)
  }

  private def handles(handler: Handler, thrown: Type)(using Context): Boolean =
    if (handler.tried.isDefined) thrown.derivesFrom(defn.ExceptionClass)
    else handler.cases.exists(clause => covers(clause, thrown) && !rethrows(clause.body))

  @annotation.tailrec
  private def rethrows(body: tpd.Tree)(using Context): Boolean = body match {
    case tpd.Apply(function, _)   => function.symbol == defn.throwMethod
    case tpd.Block(_, expression) => rethrows(expression)
    case _                        => false
  }

  private def local(thrown: tpd.Tree, tpe: Type)(using Context): Unit =
    if (!reported(thrown) && handlers.top.exists(handles(_, tpe)))
      checks(
        Check.LocalThrow,
        s"${tpe.classSymbol.name} is thrown here only for the handler around it to turn into a result; " +
          "return the result instead",
        thrown.srcPos
      )

  // A throw standing in for the absent value of an Option, Either or Try in code that returns failure as a value.
  private def default(application: tpd.Apply)(using Context): Unit = {
    val thrown = application match {
      case tpd.Apply(tpd.Select(receiver, name), List(argument))
          if name.toString == "getOrElse" && Trees.optional(receiver.tpe.widen) => Some(argument)
      case tpd.Apply(tpd.TypeApply(tpd.Select(receiver, name), _), List(argument))
          if name.toString == "getOrElse" && Trees.optional(receiver.tpe.widen) => Some(argument)
      case tpd.Apply(tpd.Apply(tpd.TypeApply(tpd.Select(receiver, name), _), List(argument)), _)
          if name.toString == "fold" && receiver.tpe.widen.derivesFrom(defn.OptionClass) => Some(argument)
      case _ => None
    }
    thrown.map(Calls.peelInlined(_)).collect {
      case raised @ tpd.Apply(function, _) if function.symbol == defn.throwMethod => raised
    }.filter(_ => results.top.exists(channel(_))).foreach { raised =>
      reported += raised
      checks(
        Check.ThrowInDefault,
        "a throw stands in for the absent value in code returning failure as a value; " +
          "return it instead, as toRight does",
        raised.srcPos
      )
    }
  }

  private val known = mutable.HashMap.empty[Symbol, Option[Partials.Partial]]

  private def partial(symbol: Symbol)(using Context): Option[Partials.Partial] =
    if (!symbol.exists) None
    else
      known.getOrElseUpdate(
        symbol,
        (symbol :: symbol.allOverriddenSymbols.toList).view.flatMap(candidate =>
          partials.get(Calls.qualified(candidate))
        ).headOption
      )

  private def partialCall(select: tpd.Select)(using Context): Unit =
    if (partial(select.symbol).isDefined && !boundedRegexGroup(select))
      handlers.top.headOption.foreach(_.partial += select)

  private def immutableBinding(symbol: Symbol)(using Context): Boolean =
    !symbol.is(Flags.Mutable) &&
      (symbol.owner.isTerm || symbol.owner.is(Flags.Module) || symbol.owner.is(Flags.Final) ||
        symbol.is(Flags.Private) || symbol.is(Flags.Final))

  private def maxRegexDigits(symbol: Symbol)(using Context): Option[Int] =
    if (!symbol.exists) None
    else
      Calls.qualified(symbol) match {
        case "scala.collection.StringOps.toInt"  => Some(9)
        case "scala.collection.StringOps.toLong" => Some(18)
        case _                                   => None
      }

  private def boundedRegexGroup(select: tpd.Select)(using Context): Boolean =
    maxRegexDigits(select.symbol).exists { limit =>
      Calls.peelInlined(resolveBinding(select.qualifier)) match {
        case tpd.Apply(method @ tpd.Select(receiver, _), List(argument)) if isRegexMatchGroup(method.symbol) =>
          (for {
            group   <- intLiteral(argument) if group >= 1
            pattern <- regexPattern(receiver)
          } yield RegexDigits.bounded(pattern, group, limit)).getOrElse(false)
        case _ => false
      }
    }

  private def isRegexMatchType(tpe: Type)(using Context): Boolean =
    tpe.widen.baseClasses.exists(cls => Calls.qualified(cls) == "scala.util.matching.Regex.MatchData")

  private def isRegexMatchGroup(symbol: Symbol)(using Context): Boolean =
    symbol.exists && symbol.name.toString == "group" &&
      (symbol :: symbol.allOverriddenSymbols.toList).exists { candidate =>
        val name = Calls.qualified(candidate)
        name == "scala.util.matching.Regex.MatchData.group" || name == "scala.util.matching.Regex.Match.group"
      }

  @annotation.tailrec
  private def resolveBinding(tree: tpd.Tree, seen: Set[Symbol] = Set.empty)(using Context): tpd.Tree =
    Calls.unconverted(tree) match {
      case reference @ (_: tpd.Ident | _: tpd.Select)
          if reference.symbol.exists && !seen(reference.symbol) && bindings.contains(reference.symbol) =>
        resolveBinding(bindings(reference.symbol), seen + reference.symbol)
      case other => other
    }

  private def intLiteral(tree: tpd.Tree)(using Context): Option[Int] = Calls.peelInlined(tree) match {
    case tpd.Literal(constant) if constant.tag == Constants.IntTag => Some(constant.intValue)
    case _                                                         => None
  }

  private def stringLiteral(tree: tpd.Tree, seen: Set[Symbol])(using Context): Option[String] =
    Trees.string(tree, resolveBinding(_, seen))

  private def regexLiteral(tree: tpd.Tree, seen: Set[Symbol])(using Context): Option[String] =
    Calls.peelInlined(tree) match {
      case tpd.Apply(function, pattern :: _)
          if function.symbol.isConstructor &&
            Calls.qualified(function.symbol.owner) == "scala.util.matching.Regex" =>
        stringLiteral(pattern, seen)
      case other =>
        Calls.selected(other)
          .filter(select =>
            select.name.toString == "r" && Calls.qualified(select.symbol.owner) == "scala.collection.StringOps"
          )
          .flatMap(select => stringLiteral(select.qualifier, seen))
    }

  private def regexPattern(tree: tpd.Tree, seen: Set[Symbol] = Set.empty)(using Context): Option[String] =
    Calls.unconverted(tree) match {
      case reference @ (_: tpd.Ident | _: tpd.Select) if reference.symbol.exists && !seen(reference.symbol) =>
        val nextSeen = seen + reference.symbol
        matches.get(reference.symbol)
          .orElse(bindings.get(reference.symbol).flatMap(regexPattern(_, nextSeen)))
          .orElse(regexLiteral(reference, nextSeen))
      case application: tpd.Apply =>
        Calls.selected(application.fun) match {
          case Some(select)
              if Exceptions.MatchProducers(select.name.toString) ||
                Exceptions.MatchPreservers(select.name.toString) =>
            regexPattern(select.qualifier, seen)
          case _ => regexLiteral(application, seen)
        }
      case select: tpd.Select =>
        if (select.name.toString == "get" && select.qualifier.tpe.widen.derivesFrom(defn.OptionClass))
          regexPattern(select.qualifier, seen)
        else regexLiteral(select, seen)
      case _ => None
    }

  private def bindMatchLambda(function: tpd.Tree, arguments: List[tpd.Tree])(using Context): Unit =
    Calls.selected(function).filter(select => Exceptions.MatchConsumers(select.name.toString)).foreach { select =>
      regexPattern(select.qualifier).foreach { pattern =>
        val position = if (select.name.toString == "foldLeft") 1 else 0
        arguments.foreach { argument =>
          Calls.lambda(argument) match {
            case Some(definition) =>
              definition.termParamss.flatten.lift(position).foreach(param => matches(param.symbol) = pattern)
            case None if select.name.toString == "collect" =>
              Calls.peelInlined(argument) match {
                case tpd.Block(List(anon: tpd.TypeDef), _) =>
                  anon.rhs.foreachSubTree {
                    case method: tpd.DefDef if method.name.toString == "applyOrElse" =>
                      method.termParamss.flatten.headOption.foreach(param => matches(param.symbol) = pattern)
                    case _ => ()
                  }
                case _ => ()
              }
            case None => ()
          }
        }
      }
    }

  private def bindMatchCases(selector: tpd.Tree, cases: List[tpd.CaseDef])(using Context): Unit =
    regexPattern(selector).foreach { pattern =>
      val directMatch = isRegexMatchType(selector.tpe.widen)
      cases.foreach { clause =>
        val bound = Calls.peelInlined(clause.pat) match {
          case pat: tpd.Bind if directMatch => Some(pat.symbol)
          case tpd.UnApply(fun, _, List(pat: tpd.Bind)) if Calls.qualified(fun.symbol) == "scala.Some.unapply" =>
            Some(pat.symbol)
          case _ => None
        }
        bound.foreach(matches(_) = pattern)
      }
    }

  private def throwsCall(tree: tpd.Tree)(using Context): Unit = if (tree.symbol.exists) {
    val name    = Calls.qualified(tree.symbol)
    val matched = throwing.matching(name)
    if (matched.nonEmpty)
      handlers.top.headOption.foreach(_.boundary +=
        ((
          tree,
          matched.flatMap(_._2),
          matched.exists((pattern, _) => Throwing.varies(pattern.regex))
        )))
  }

  private def helperCall(symbol: Symbol)(using Context): Unit = helpers.get(symbol) match {
    case Some((_, types)) => calls.getOrElseUpdate(symbol, mutable.ArrayBuffer.empty) += (types -> handlers.top)
    case None             => handlers.top.foreach(_.sharers ++= escapes(symbol))
  }

  private def covered(types: Set[Type], around: List[Handler])(using Context): Boolean =
    types.forall(tpe => around.exists(handles(_, tpe)))

  // A helper's failure is shared when each handler that covers it also covers another call that throws the same type.
  private def shared(types: Set[Type], around: List[Handler])(using Context): Boolean =
    around.filter(handler => types.exists(handles(handler, _))).forall(handler =>
      types.forall(tpe => handler.sharers.exists(tpe <:< _))
    )

  // The exceptions a build method throws outside its handlers, directly or through the build methods it calls.
  private def escapes(symbol: Symbol)(using Context): Set[Type] =
    escaping.getOrElse(
      symbol,
      bodies.get(symbol).fold(Set.empty[Type]) { definition =>
        escaping(symbol) = Set.empty
        val thrown = Thrown()
        val result = thrown.of(definition.rhs) ++ thrown.invoked.toSet.flatMap(escapes(_))
        escaping(symbol) = result
        result
      }
    )

  private def tried(candidate: tpd.Tree)(using Context): Option[(tpd.Tree, tpd.Tree)] =
    Calls.peelInlined(candidate) match {
      case application @ tpd.Apply(function, List(argument))
          if Calls.qualified(function.symbol) == "scala.util.Try.apply" =>
        Some(application -> Calls.peelInlined(argument))
      case _ => None
    }

  // A flattened Try of a call that already returns an Option reports its failure as the absence it returns itself.
  private def conflated(tree: tpd.Tree)(using Context): Unit = tree match {
    case tpd.Apply(function, arguments) =>
      Calls.selected(function).flatMap(select =>
        if (select.name.toString == "flatten" && select.symbol.owner == defn.OptionClass)
          Calls.peelInlined(select.qualifier) match {
            case tpd.Select(qualifier, name) if name.toString == "toOption" => Some(qualifier)
            case _                                                          => None
          }
        else
          Option.when(
            Calls.qualified(select.symbol) == "scala.util.Try.getOrElse" &&
              arguments.map(Calls.peelInlined(_).symbol).map(Calls.qualified(_)) == List("scala.None")
          )(select.qualifier)
      ).flatMap(tried(_)).filter((_, argument) =>
        argument.tpe.widen.derivesFrom(defn.OptionClass)
      ).foreach { (call, argument) =>
        conflating += call
        checks(
          Check.ConflatedFailure,
          s"${Trees.text(call)} reports a failure of ${Trees.text(argument)} as the absence it returns itself; " +
            "match the Try to tell the two apart, or drop it if the call cannot fail",
          tree.srcPos
        )
      }
    case _ => ()
  }

  private def carried(tree: tpd.Tree)(using Context): Option[tpd.Tree] =
    tried(tree).map((call, _) => call).orElse(
      Calls.selected(Calls.peelInlined(tree)).filter(select => Exceptions.FailureKeeping(select.name.toString))
        .flatMap(select => carried(select.qualifier))
    )

  private def defaulted(application: tpd.Apply)(using Context): Unit = {
    val selected = application.fun match {
      case select: tpd.Select                   => Some(select)
      case tpd.TypeApply(select: tpd.Select, _) => Some(select)
      case _                                    => None
    }
    selected.filter(select =>
      (select.name.toString, application.args) match {
        case ("getOrElse" | "orElse", List(fallback)) => !stated(fallback)
        case ("fold", List(absent))                   => !stated(absent)
        case ("fold", List(handler, _))               => unread(handler)
        case ("recover", List(handler))               => unread(handler)
        case _                                        => false
      }
    ).flatMap(select => carried(select.qualifier)).foreach(call => swallows += ((application, call)))
  }

  private def stated(fallback: tpd.Tree)(using Context): Boolean = {
    val bare = Calls.peelInlined(fallback)
    bare.tpe.widen.isRef(defn.NothingClass) || bare.symbol == defn.NoneModule ||
    (bare match {
      case tpd.Apply(function, _) =>
        val name = Calls.qualified(function.symbol)
        name == "scala.util.Failure.apply" || name == "scala.util.Left.apply"
      case _ => false
    })
  }

  private def unread(handler: tpd.Tree)(using Context): Boolean = Calls.lambda(handler).exists { definition =>
    val parameters                                      = definition.termParamss.flatten.map(_.symbol)
    def mentions(tree: tpd.Tree, symbols: List[Symbol]) = tree.existsSubTree(part => symbols.contains(part.symbol))
    definition.rhs match {
      case tpd.Match(selector, cases) if parameters.contains(selector.symbol) =>
        !cases.forall(clause => stated(clause.body)) && cases.forall { clause =>
          val bound = parameters ++ Trees.binders(clause.pat)
          !mentions(clause.guard, bound) && !mentions(clause.body, bound)
        }
      case body => !stated(body) && !mentions(body, parameters)
    }
  }

  // A Try around one partial call whose failure is then discarded, where the call has an Option alternative.
  private def redundant(tree: tpd.Tree)(using Context): Unit = {
    val shape: Option[(tpd.Tree, String => String)] = tree match {
      case tpd.Select(qualifier, name) if name.toString == "toOption" || name.toString == "isSuccess" =>
        Some(qualifier -> (alternative => if (name.toString == "toOption") alternative else s"$alternative.isDefined"))
      case tpd.Apply(tpd.TypeApply(tpd.Select(qualifier, name), _), List(fallback)) if name.toString == "getOrElse" =>
        Some(qualifier -> (alternative => s"$alternative.getOrElse(${Trees.text(fallback)})"))
      case tpd.Apply(tpd.TypeApply(tpd.Select(tpd.Select(tpd.Select(qualifier, either), left), map), _), List(function))
          if either.toString == "toEither" && left.toString == "left" && map.toString == "map" =>
        Calls.lambda(function).filter(definition =>
          definition.termParamss.flatten.forall(parameter =>
            !definition.rhs.existsSubTree(_.symbol == parameter.symbol)
          )
        ).map(definition => qualifier -> (alternative => s"$alternative.toRight(${Trees.text(definition.rhs)})"))
      case _ => None
    }
    shape.flatMap((qualifier, replace) => tried(qualifier).map((call, argument) => (call, argument, replace))).foreach {
      (call, argument, replace) =>
        val (converted, member, arguments) = argument match {
          case tpd.Apply(select @ tpd.Select(receiver, _), arguments) => (receiver, select, arguments)
          case select @ tpd.Select(receiver, _)                       => (receiver, select, Nil)
          case other                                                  => (other, other, Nil)
        }
        // Methods such as StringOps.toInt reach their receiver through an implicit conversion.
        val receiver = converted match {
          case tpd.Apply(function, List(inner)) if function.symbol.is(Flags.Implicit) => inner
          case other                                                                  => other
        }
        partial(member.symbol).filter(_.optional).filterNot(_ =>
          receiver.existsSubTree(inner => partial(inner.symbol).isDefined)
        ).foreach { alternative =>
          quiet += call
          val stable = (receiver :: arguments).forall(stableTree(_))
          val text   = s"${Trees.text(receiver)}.${alternative.alternative}" +
            (if (arguments.isEmpty) "" else arguments.map(Trees.text(_)).mkString("(", ", ", ")"))
          checks(
            Check.RedundantTry,
            s"Try around ${member.symbol.name} only discards its failure; use ${alternative.alternative}",
            tree.srcPos,
            if (stable) List(ActionPatch(tree.sourcePos, replace(text))) else Nil
          )
        }
    }
  }

  private def stableTree(tree: tpd.Tree)(using Context): Boolean = tree match {
    case _: tpd.Ident | _: tpd.Literal | _: tpd.This => true
    case tpd.Select(qualifier, _)                    => tree.symbol.isStableMember && stableTree(qualifier)
    case _                                           => false
  }

  private def wholeTry(argument: tpd.Tree, select: tpd.Select)(using Context): Boolean =
    Calls.peelInlined(argument) match {
      case tpd.Apply(member: tpd.Select, _) => member eq select
      case member: tpd.Select               => member eq select
      case _                                => false
    }

  private def finish(handler: Handler, tree: tpd.Tree)(using Context): Unit = {
    val catches = handler.tried.isDefined || handler.cases.exists(clause =>
      catchAll(clause) || covers(clause, NoSuchElement) || covers(clause, NumberFormat)
    )
    val singleTried =
      handler.tried.exists(argument => handler.partial.size == 1 && wholeTry(argument, handler.partial.head))
    if (catches && handler.partial.nonEmpty && !quiet(tree) && !singleTried)
      handler.partial.sortBy(_.span.end).foreach { select =>
        partial(select.symbol).foreach { found =>
          checks(
            Check.PartialInTry,
            s"${select.symbol.name} throws for missing or malformed values inside a handler; use " +
              s"${found.alternative} and keep the handler for what must throw",
            select.srcPos
          )
        }
      }
    if (handler.boundary.nonEmpty) {
      val exceptions = handler.boundary.flatMap(_._2).distinct.map(_.split('.').last)
      val callees    = handler.boundary.map(_._1.symbol.name.toString).distinct
      val platforms  =
        if (handler.boundary.exists(_._3))
          " on this platform; other platforms throw differently, so cross-built code classifies them in one place"
        else ""
      val message =
        if (handler.partial.isEmpty)
          s"catching everything here also turns defects into results; catch ${exceptions.mkString(" | ")}, " +
            s"which ${callees.mkString(", ")} ${verb(callees)}$platforms"
        else {
          val (names, alternatives) = replacements(handler)
          s"catching everything here also turns defects into results, but ${names.mkString(", ")} ${verb(names)} " +
            s"exceptions a catch for what ${callees.mkString(", ")} ${verb(callees)} would miss; replace " +
            s"${if (names.sizeIs == 1) "it" else "them"} with ${alternatives.mkString(", ")} first"
        }
      handler.cases.filter(clause => catchAll(clause) && value(clause.body)).foreach(clause =>
        checks(Check.BroadCatch, message, clause.pat.srcPos)
      )
    }
    handler.cases.foreach(discarded(_))
  }

  private def replacements(handler: Handler)(using Context): (List[String], List[String]) = {
    val ordered = handler.partial.sortBy(_.span.end).toList
    (
      ordered.map(_.symbol.name.toString).distinct,
      ordered.flatMap(select => partial(select.symbol).map(_.alternative)).distinct
    )
  }

  private def verb(names: Iterable[String]): String = if (names.size == 1) "throws" else "throw"

  private def value(body: tpd.Tree)(using Context): Boolean = {
    val tpe = body.tpe.widen
    !tpe.isRef(defn.UnitClass) && !tpe.isRef(defn.NothingClass) && !rethrows(body)
  }

  // An error value with a place for the cause, built without it while the caught exception goes unnamed or unused.
  private def discarded(clause: tpd.CaseDef)(using Context): Unit = {
    val bound = Trees.binders(clause.pat)
    if (!bound.exists(symbol => clause.body.existsSubTree(_.symbol == symbol))) {
      val dropped = clause.body.filterSubTrees {
        case application: tpd.Apply => constructs(application)
        case _                      => false
      }
      dropped.headOption.foreach(construction =>
        checks(
          Check.DiscardedCause,
          s"the caught exception is dropped although ${construction.symbol.owner.name.toString.stripSuffix("$")} has a " +
            "place for its cause; pass it on",
          construction.srcPos
        )
      )
    }
  }

  private def constructs(application: tpd.Apply)(using Context): Boolean = {
    val callee = application.fun.symbol
    Trees.constructs(callee) &&
    Trees.parameters(application).zip(application.args).exists((parameter, argument) =>
      cause(parameter.info) && dropped(argument)
    )
  }

  private def cause(tpe: Type)(using Context): Boolean = {
    val widened = tpe.widen
    widened <:< defn.ThrowableType ||
    widened.derivesFrom(defn.OptionClass) && widened.argInfos.headOption.exists(_ <:< defn.ThrowableType)
  }

  private val Handlers = Set("handleError", "handleErrorWith", "recover", "recoverWith", "redeem", "redeemWith")

  private def cats(symbol: Symbol)(using Context): Boolean = symbol.exists &&
    Calls.qualified(symbol).startsWith("cats.")

  private def swallowed(application: tpd.Apply)(using Context): Unit = if (!finalizing.top) {
    val method = application.symbol
    if (cats(method) && Handlers(method.name.toString))
      application.args.headOption.flatMap(Calls.lambda(_)).filter(ignoring(_)).foreach(_ =>
        checks(Check.DiscardedEffectError, discarding(method.name.toString), application.srcPos)
      )
    else if (cats(method) && method.name.toString == "void" && application.args.headOption.exists(attempt(_)))
      checks(Check.DiscardedEffectError, discarding("attempt.void"), application.srcPos)
  }

  private def voided(select: tpd.Select)(using Context): Unit =
    if (!finalizing.top && cats(select.symbol) && select.name.toString == "void" && attempt(select.qualifier))
      checks(Check.DiscardedEffectError, discarding("attempt.void"), select.srcPos)

  private def attempt(tree: tpd.Tree)(using Context): Boolean = {
    val bare   = Calls.unconverted(tree)
    val symbol = bare.symbol
    cats(symbol) && symbol.name.toString == "attempt" && !deferredComplete(bare)
  }

  private def deferredComplete(tree: tpd.Tree)(using Context): Boolean = {
    val receiver = tree match {
      case tpd.Select(qualifier, _)     => Some(qualifier)
      case tpd.Apply(_, List(argument)) => Some(argument)
      case _                            => None
    }
    receiver.map(Calls.unconverted(_).symbol).exists(symbol =>
      cats(symbol) && symbol.name.toString == "complete" && Calls.qualified(symbol.owner).contains("Deferred")
    )
  }

  private def discarding(call: String): String =
    s"$call drops the error and yields a unit; handle or log the error, or mark an expected failure with " +
      "@SuppressWarnings(Array(\"bonsai:discarded-effect-error\"))"

  private def ignoring(definition: tpd.DefDef)(using Context): Boolean = {
    val parameters = definition.termParamss.flatten.map(_.symbol)
    definition.rhs match {
      case tpd.Match(selector, cases) if parameters.contains(selector.symbol) =>
        cases.nonEmpty && cases.forall(clause =>
          catchAll(clause) && Trees.binders(clause.pat).forall(bound =>
            !clause.body.existsSubTree(_.symbol == bound)
          ) && unitLike(clause.body)
        )
      case body =>
        parameters.sizeIs == 1 && !body.existsSubTree(reference => parameters.contains(reference.symbol)) &&
        unitLike(body)
    }
  }

  private def unitLike(tree: tpd.Tree)(using Context): Boolean = Calls.peelInlined(tree) match {
    case tpd.Literal(constant)                                            => constant.tag == Constants.UnitTag
    case unit if cats(unit.symbol) && unit.symbol.name.toString == "unit" => true
    case pure: tpd.Apply if cats(pure.symbol) && pure.symbol.name.toString == "pure" =>
      Calls.arguments(pure).exists(unitLike(_)) ||
      Calls.selected(pure.fun).exists(select => unitLike(Calls.unconverted(select.qualifier)))
    case _ => false
  }

  private def dropped(argument: tpd.Tree)(using Context): Boolean = argument match {
    case tpd.Literal(constant) => constant.tag == Constants.NullTag
    case other                 =>
      other.symbol.name.is(DefaultGetterName) || other.symbol == defn.NoneModule
  }

  // Private and local methods that throw for none of their own handlers, with what they throw.
  private def throwingHelpers(tree: tpd.Tree)(using Context): Unit = {
    val candidates = tree.filterSubTrees {
      case definition: tpd.DefDef =>
        val symbol = definition.symbol
        !symbol.isAnonymousFunction && !symbol.is(Flags.Synthetic) && Trees.confined(symbol)
      case _ => false
    }.collect { case definition: tpd.DefDef => definition }
    val declared = candidates.toSet
    // An exception the unit declares for itself and throws unhandled from visible methods is its failure channel,
    // which helpers may share.
    val channel = tree.filterSubTrees {
      case definition: tpd.DefDef =>
        !definition.symbol.isAnonymousFunction && !definition.symbol.is(Flags.Synthetic) &&
        !declared(definition)
      case _ => false
    }.view.collect { case definition: tpd.DefDef => definition }
      .flatMap(definition => Thrown().of(definition.rhs).filter(_.classSymbol.source == tree.source)).toSet
    candidates.foreach(definition =>
      Thrown().of(definition.rhs) match {
        case types if types.nonEmpty && !types.forall(tpe => channel.exists(tpe <:< _)) =>
          helpers(definition.symbol) = definition -> types
        case _ => ()
      }
    )
  }

  // What a body throws outside its own handlers and the functions it defines.
  private class Thrown extends tpd.TreeTraverser {
    private val found                = mutable.Set.empty[Type]
    val invoked: mutable.Set[Symbol] = mutable.Set.empty[Symbol]

    def of(body: tpd.Tree)(using Context): Set[Type] = {
      traverse(body)
      found.toSet
    }

    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case tpd.Try(_, _, _)                                                            => ()
      case definition: tpd.DefDef if definition.symbol.isAnonymousFunction             => ()
      case tpd.Apply(function, List(exception)) if function.symbol == defn.throwMethod =>
        found += exception.tpe.widen
      case reference: (tpd.Ident | tpd.Select) =>
        invoked += reference.symbol
        traverseChildren(tree)
      case _ => traverseChildren(tree)
    }
  }
}
