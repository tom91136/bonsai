package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.ExprType
import dotty.tools.dotc.core.Types.OrType
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable

private[analysis] object Throwers {

  /** A method of the build that throws on bad input while every production caller turns the failure into a result. */
  case class Method(name: String, key: String, node: String, thrown: Vector[String], sites: Int, line: Int)

  object Model {
    val empty: Model = Model(Vector.empty)
  }

  case class Model(methods: Vector[Method]) {
    def excluding(named: String => Boolean): Model = Model(methods.filterNot(method => named(method.node)))

    def joined(other: Model): Model = Model((methods ++ other.methods).distinct)
  }

  private val Logging = Set("warn", "error", "info", "debug", "trace", "log", "println", "print")

  def findings(model: Model, nodes: Map[String, Node], calledByJava: Set[String]): Vector[Finding] =
    model.methods.filterNot(method => calledByJava(method.key)).flatMap { method =>
      val calls = Finding.counted(method.sites, "production call")
      Finding.at(
        nodes,
        method.node,
        Finding.Rule.CaughtThrower,
        s"${Finding.short(method.name)} throws ${method.thrown.mkString(", ")} only for the handlers around its " +
          s"$calls to turn into a result; return the error as a value instead",
        line = method.line
      )
    }

  /** Whether `pattern` catches an exception of type `thrown`. */
  private def covers(pattern: tpd.Tree, thrown: Type)(using Context): Boolean = pattern match {
    case tpd.Typed(_, tpt)             => thrown <:< tpt.tpe
    case tpd.Bind(_, body)             => body.isEmpty || covers(body, thrown)
    case tpd.Alternative(alternatives) => alternatives.exists(covers(_, thrown))
    case other if nonFatal(other)      => thrown.derivesFrom(defn.ExceptionClass)
    case unapply: tpd.UnApply          => unapply.fun.tpe.widen.firstParamTypes.headOption.exists(thrown <:< _)
    case other                         => wildcard(other)
  }

  @tailrec
  private def wildcard(pattern: tpd.Tree): Boolean = pattern match {
    case tpd.Ident(name)                   => name == nme.WILDCARD
    case tpd.Bind(_, body) if body.isEmpty => true
    case tpd.Bind(_, body)                 => wildcard(body)
    case _                                 => false
  }

  @tailrec
  private def nonFatal(pattern: tpd.Tree)(using Context): Boolean = pattern match {
    case tpd.UnApply(function, _, _) =>
      function.symbol.owner.fullName.toString.startsWith("scala.util.control.NonFatal")
    case tpd.Bind(_, body) => nonFatal(body)
    case _                 => false
  }

  @tailrec
  private def rethrows(body: tpd.Tree)(using Context): Boolean = Calls.peel(body) match {
    case tpd.Apply(function, _)   => function.symbol == defn.throwMethod
    case tpd.Block(_, expression) => rethrows(expression)
    case _                        => false
  }

  /** Whether a handler's clause turns the exception it caught into a result: an Either, an Option, a logged default, or
    * any other value than `Unit`. A clause that only rethrows or swallows to `Unit` turns nothing into a result.
    */
  private def converts(body: tpd.Tree)(using Context): Boolean = {
    val tpe = body.tpe.widen
    if (tpe.isRef(defn.NothingClass)) false
    else if (tpe.derivesFrom(defn.OptionClass) || Classes.derives(tpe, "scala.util.Either")) true
    else if (logging(body)) true
    else !tpe.isRef(defn.UnitClass)
  }

  private def logging(body: tpd.Tree)(using Context): Boolean =
    body.existsSubTree {
      case application: tpd.Apply => Logging(Calls.spine(application).function.symbol.name.toString)
      case _                      => false
    }
}

/** The methods of the build that throw for their production callers to catch and turn into a result, read from the
  * trees of every class the run holds.
  */
private[analysis] class Throwers(symbols: Symbols, lines: Lines) extends tpd.TreeTraverser {
  import Throwers.*
  import symbols.*

  private case class Region(method: Option[Symbol], test: Boolean, thrown: mutable.Set[Type])
  private case class Site(
      callee: Symbol,
      from: Option[Symbol],
      test: Boolean,
      handlers: List[Handler],
      followed: Boolean
  )

  /** The handlers around a call, innermost first: `clauses` when the call sits in a `try`, and `tried` when it is the
    * argument of `scala.util.Try`, which catches every `Exception`. `converts` is what the handler turns `tried`'s
    * failure into, when it does.
    */
  private case class Handler(clauses: List[tpd.CaseDef], tried: Boolean, converts: Boolean = false) {

    /** Whether this handler catches `thrown` without letting it pass, and whether it turns it into a result. */
    def holds(thrown: Type)(using Context): Option[Boolean] =
      if (tried) Option.when(thrown.derivesFrom(defn.ExceptionClass))(converts)
      else
        clauses
          .find(clause => clause.guard.isEmpty && Throwers.covers(clause.pat, thrown))
          .flatMap(clause => Option.when(!Throwers.rethrows(clause.body))(Throwers.converts(clause.body)))
  }

  private val sites    = mutable.ArrayBuffer.empty[Site]
  private val regions  = mutable.Stack.empty[Region]
  private val thrown   = mutable.Map.empty[Symbol, Set[Type]]
  private var handlers = List.empty[Handler] // scalafix:ok DisableSyntax.var
  private var model    = Model.empty         // scalafix:ok DisableSyntax.var

  private def tryType(tpe: Type)(using Context): Boolean = tpe.derivesFrom(Classes.required("scala.util.Try"))

  /** What the method catches and turns into a result, once every unit of the run is read. */
  def finished: Model = model

  def enter(unit: tpd.Tree)(using Context): Unit = {
    handlers = Nil
    regions.clear()
    traverse(unit)
  }

  /** A method's body, or a class body or function value, whose exceptions no handler outside it covers. */
  private def within(method: Option[Symbol], test: Boolean, reset: Boolean = true)(body: => Unit): Unit = {
    val saved = handlers
    if (reset) handlers = Nil
    regions.push(Region(method, test, mutable.Set.empty))
    try body
    finally {
      val read = regions.pop()
      read.method.foreach(symbol => thrown(symbol) = thrown.getOrElse(symbol, Set.empty) ++ read.thrown.toSet)
      handlers = saved
    }
  }

  private def withHandler(handler: Handler)(body: => Unit): Unit = {
    val saved = handlers
    handlers = handler :: saved
    try body
    finally handlers = saved
  }

  private def testHere: Boolean = regions.headOption.exists(_.test)

  private def testAt(symbol: Symbol)(using Context): Boolean = testHere || nodeOf(symbol).exists(_.test)

  override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
    case definition: tpd.DefDef if definition.symbol.exists =>
      val symbol = definition.symbol
      within(Some(symbol), testAt(symbol))(traverse(definition.rhs))
    case definition: tpd.TypeDef if definition.symbol.exists && definition.symbol.isClass =>
      within(None, testAt(definition.symbol))(traverseChildren(definition))
    case tpd.Try(block, cases, finalizer) =>
      withHandler(Handler(cases, tried = false))(traverse(block))
      cases.foreach(clause => traverseChildren(clause))
      traverse(finalizer)
    case application: tpd.Apply =>
      converted(application) match {
        case Some((receiver, converts)) =>
          convertedReceiver(receiver, converts)
          application.args.foreach(argument => eagerArgument(argument))
        case None =>
          apply(application)
      }
    case inlined: tpd.Inlined =>
      inlined.bindings.foreach(traverse(_))
      traverse(inlined.expansion)
    case select: tpd.Select =>
      convertedSelect(select) match {
        case Some(receiver) => convertedReceiver(receiver, converts = true)
        case None           =>
          value(select)
          traverseChildren(tree)
      }
    case reference: tpd.Ident =>
      value(reference)
      traverseChildren(tree)
    case _ => traverseChildren(tree)
  }

  private def apply(application: tpd.Apply)(using Context): Unit = {
    val function  = Calls.spine(application).function
    val callee    = function.symbol
    val arguments = Calls.arguments(application)
    if (callee == defn.throwMethod) {
      arguments.headOption.foreach(exception => thrownHere(exception.tpe.widen))
      arguments.foreach(traverse(_))
    } else if (require(callee)) {
      thrownHere(Classes.required("java.lang.IllegalArgumentException").typeRef)
      arguments.foreach(traverse(_))
    } else if (tryApplication(callee)) {
      arguments.headOption.foreach(argument =>
        withHandler(Handler(Nil, tried = true))(traverse(argument))
      )
      arguments.drop(1).foreach(traverse(_))
    } else {
      if (callee.is(Flags.Method) && !callee.isConstructor && key(callee).isDefined)
        sites += Site(
          callee,
          regions.headOption.flatMap(_.method),
          testHere,
          handlers,
          followed = true
        )
      Calls.selected(function).foreach(select => traverse(select.qualifier))
      val clauses = if (callee.exists) Calls.termClauses(callee).flatten else Nil
      val eager   = eagerFunction(function)
      arguments.zipWithIndex.foreach { (argument, index) =>
        if (Calls.lambda(argument).isDefined || clauses.lift(index).exists(byName(_))) {
          if (eager) eagerArgument(argument)
          else deferredArgument(argument)
        } else traverse(argument)
      }
    }
  }

  private def thrownHere(tpe: Type)(using Context): Unit =
    if (heldAt(handlers, tpe).isEmpty)
      regions.headOption.foreach(region => if (region.method.isDefined) region.thrown += tpe)

  private def converted(application: tpd.Apply)(using Context): Option[(tpd.Tree, Boolean)] =
    Calls.selected(Calls.peelInlined(application.fun))
      .filter(select => tryType(select.qualifier.tpe.widen))
      .flatMap { select =>
        select.name.toString match {
          case "toEither" | "toOption" => Some(select.qualifier -> true)
          case "fold"                  => application.args.headOption.map(select.qualifier -> failureConverts(_))
          case "getOrElse"             => application.args.headOption.map(select.qualifier -> Throwers.converts(_))
          case _                       => None
        }
      }

  /** A Try converted by a selection without an application, as a nullary `toEither` or `toOption` is. */
  private def convertedSelect(select: tpd.Select)(using Context): Option[tpd.Tree] =
    Option.when(tryType(select.qualifier.tpe.widen) && Set("toEither", "toOption")(select.name.toString))(
      select.qualifier
    )

  private def failureConverts(argument: tpd.Tree)(using Context): Boolean =
    Calls.lambda(argument).exists(definition => Throwers.converts(definition.rhs))

  private def convertedReceiver(receiver: tpd.Tree, converts: Boolean)(using Context): Unit =
    Calls.peelInlined(receiver) match {
      case application: tpd.Apply if tryApplication(Calls.spine(application).function.symbol) =>
        Calls.arguments(application).headOption.foreach(argument =>
          withHandler(Handler(Nil, tried = true, converts = converts))(traverse(argument))
        )
      case other => traverse(other)
    }

  private def tryApplication(callee: Symbol)(using Context): Boolean =
    callee.exists && Calls.qualified(callee) == "scala.util.Try.apply"

  private def require(callee: Symbol)(using Context): Boolean =
    callee.exists && Set("scala.Predef.require", "scala.require")(Calls.qualified(callee))

  private def value(reference: tpd.Tree)(using Context): Unit = {
    val symbol = reference.symbol
    if (
      symbol.exists && symbol.is(Flags.Method) && !symbol.isConstructor && !symbol.isAnonymousFunction &&
      key(symbol).isDefined
    ) sites += Site(symbol, regions.headOption.flatMap(_.method), testHere, handlers, followed = false)
  }

  private def eagerArgument(argument: tpd.Tree)(using Context): Unit = Calls.lambda(argument) match {
    case Some(definition) => within(Some(definition.symbol), testHere, reset = false)(traverse(definition.rhs))
    case None             => traverse(argument)
  }

  private def deferredArgument(argument: tpd.Tree)(using Context): Unit = Calls.lambda(argument) match {
    case Some(definition) => within(Some(definition.symbol), testHere)(traverse(definition.rhs))
    case None             => within(None, testHere)(traverse(argument))
  }

  private def eagerFunction(function: tpd.Tree)(using Context): Boolean =
    Calls.selected(function).exists { select =>
      val receiver = select.qualifier.tpe.widen
      receiver.derivesFrom(defn.OptionClass) ||
      Classes.derives(
        receiver,
        "scala.util.Either",
        "scala.util.Try",
        "scala.collection.IterableOnce",
        "scala.collection.ArrayOps"
      )
    }

  private def byName(parameter: Symbol)(using Context): Boolean =
    parameter.exists && !parameter.is(Flags.StableRealizable) && parameter.info.isInstanceOf[ExprType]

  /** The methods whose failure every production caller turns into a result, and the exceptions each throws. */
  def finish()(using Context): Unit = {
    val escaping = mutable.Map.from(thrown)
    var changed  = true // scalafix:ok DisableSyntax.var
    while (changed) {
      changed = false
      sites.foreach { site =>
        site.from.filter(_ => site.followed).foreach { from =>
          val escaped = escaping.getOrElse(site.callee, Set.empty).filter(tpe => heldAt(site.handlers, tpe).isEmpty)
          val added   = escaped -- escaping.getOrElse(from, Set.empty)
          if (added.nonEmpty) {
            escaping(from) = escaping.getOrElse(from, Set.empty) ++ added
            changed = true
          }
        }
      }
    }
    model = Model(
      escaping.toVector
        .filter((method, types) => types.nonEmpty && candidate(method))
        .flatMap((method, types) => reported(method, types))
        .sortBy(method => (method.name, method.node))
    )
  }

  private def reported(method: Symbol, types: Set[Type])(using Context): Option[Method] = {
    // A handler that covers the union of the types covers each of them, which keeps the check linear in the call sites.
    val failure    = types.reduceLeft((left, right) => OrType(left, right, soft = false))
    val production = sites.filter(site => site.callee == method && !site.test)
    val converted  = production.forall(site => site.followed && heldAt(site.handlers, failure).contains(true))
    Option.when(production.nonEmpty && converted)(
      Method(
        qualifiedName(method),
        methodKey(method, fieldsOf(method)),
        nodeOf(method).fold(Finding.simple(qualifiedName(method)))(_.name),
        types.toVector.map(tpe => display(tpe)).distinct.sorted,
        production.size,
        lines.line(method.sourcePos)
      )
    )
  }

  private def heldAt(handlers: List[Handler], thrown: Type)(using Context): Option[Boolean] =
    handlers.view.map(_.holds(thrown)).collectFirst { case Some(converts) => converts }

  private def candidate(method: Symbol)(using Context): Boolean =
    method.is(Flags.Method) && !method.isConstructor && !method.isAnonymousFunction && !method.is(Flags.Synthetic) &&
      !method.name.is(DefaultGetterName) && method.owner.isClass && !method.allOverriddenSymbols.hasNext &&
      !exported(method) && nodeOf(method).isDefined

  private def display(thrown: Type)(using Context): String = {
    val symbol = thrown.widen.classSymbol
    if (symbol.exists) symbol.name.toString else thrown.show
  }
}
