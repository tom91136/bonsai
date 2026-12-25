package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Contexts.ctx
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.NameKinds.DefaultGetterName
import dotty.tools.dotc.core.NameKinds.InlineAccessorName
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Symbols.requiredClass
import dotty.tools.dotc.core.Types.NamedType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeTraverser
import dotty.tools.dotc.util.Spans.Span
import net.kurobako.bonsai.analysis.Placements.*
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object References {

  // The classes a type names, with their parents, not those only its prefixes name.
  object ClassesNamed {
    def of(tpe: Type)(using Context): Vector[Symbol] = {
      val found = mutable.LinkedHashSet.empty[Symbol]
      Traverser(found).traverse(tpe)
      found.toVector
    }

    private class Traverser(found: mutable.Set[Symbol])(using Context) extends TypeTraverser {
      def traverse(tpe: Type): Unit = tpe.dealias match {
        case named: NamedType =>
          val symbol =
            if (named.symbol.isTerm && named.symbol.is(Flags.Module)) named.symbol.moduleClass else named.symbol
          if (symbol.isClass) found ++= symbol.asClass.baseClasses
        case other => traverseChildren(other)
      }
    }
  }

  // Methods returning an effect that run again until the effect stops: one that continues into itself through
  // `flatMap` or `>>`, repeats itself with `foreverM`, or steps with `tailRecM`. Each pass of such a loop runs the
  // whole body, as a pass of a `while` does. Only a continuation that names the method itself counts, so a recursion
  // through another method, mutual recursion among them, is not found.
  object Recursion {
    private val Continuing = Set("flatMap", ">>")
    private val Repeating  = Set("foreverM", "tailRecM")

    /** Whether `method`, whose body is `body`, loops. */
    def loop(method: Symbol, body: tpd.Tree, library: Library)(using Context): Boolean =
      method.is(Flags.Method) && library.deferred(method.info) && body.existsSubTree(continues(_, method, library))

    private def continues(tree: tpd.Tree, method: Symbol, library: Library)(using Context): Boolean = tree match {
      case application: tpd.Apply =>
        Continuing(called(application.fun)) && library.deferred(application.tpe) &&
        application.args.exists(refers(_, method))
      case reference @ (tpd.Ident(_) | tpd.Select(_, _)) => Repeating(reference.symbol.name.decode.toString)
      case _                                             => false
    }

    private def refers(tree: tpd.Tree, method: Symbol)(using Context): Boolean = tree.existsSubTree {
      case reference @ (tpd.Ident(_) | tpd.Select(_, _)) => reference.symbol == method
      case _                                             => false
    }

    @annotation.tailrec
    private def called(function: tpd.Tree)(using Context): String = function match {
      case tpd.Apply(inner, _)     => called(inner)
      case tpd.TypeApply(inner, _) => called(inner)
      case other                   => other.symbol.name.decode.toString
    }
  }
}

private class References(components: Components, fragments: Fragments)(using Context)
    extends tpd.TreeTraverser {
  import References.*
  import components.*

  private val owners                          = mutable.Stack.empty[Option[String]]
  private val uses                            = mutable.Stack.empty[Option[Use]]
  private val methodKeys                      = mutable.Map.empty[Symbol, Option[String]]
  private val methods                         = mutable.Stack.empty[Symbol]
  private val entered                         = mutable.Set.empty[Symbol]
  private def enclosingMethod: Option[Symbol] = methods.find(method => method.is(Flags.Method) && method.owner.isClass)
  private def innermostMethod: Option[Symbol] =
    methods.find(method => method.is(Flags.Method) && !method.isAnonymousFunction)
  // Whether the tree being traversed runs once per iteration of a loop, and the extent of the innermost loop.
  private val looping = mutable.Stack(false)
  private val loops   = mutable.Stack(Span(0))
  // Synthetic methods such as case class `apply` and `copy` forward their parameters, which says nothing about callers.
  private val synthetic = mutable.Stack(false)
  // Inline expansion happens after pickling, so the givens it summons are only visible through their imports.
  private val imports   = mutable.Stack(mutable.Set.empty[String])
  private val methodsOf = mutable.HashMap.empty[Symbol, Map[String, List[Symbol]]]
  private val parents   = mutable.Set.empty[tpd.Tree]
  // Read by the callback of `types` while it traverses the type of one tree.
  private var parent = false // scalafix:ok DisableSyntax.var
  private val feeds  = Feeds(callSites)
  // The fields the tree being recorded only passes on to their own next values, read by the callback of `types` too.
  private var fed = Set.empty[Symbol] // scalafix:ok DisableSyntax.var
  // The reads of fields that a call of `min` or `max` combines, kept until the traversal reaches them.
  private val combining = mutable.Set.empty[tpd.Tree]
  private val types     = TypeReferences { symbol =>
    symbols.refer(user, symbol)
    read(symbol)
    if (!parent) dispatching.asType(symbol)
  }

  // The methods the compiler writes for a case class read every field.
  private def read(tree: tpd.Tree): Unit = read(tree.symbol, combining(tree))

  private def read(symbol: Symbol): Unit = read(symbol, bounded = false)

  private def read(symbol: Symbol, bounded: Boolean): Unit =
    if (!(synthetic.top && symbol.is(Flags.ParamAccessor)) && !entered(symbol))
      recorder.use(symbol, user.map(_.copy(feeding = fed(symbol), bounded = bounded)))

  private def owner: Option[String] = if (owners.isEmpty) None else owners.top

  private def user: Option[Use] = if (uses.isEmpty) None else uses.top

  private def caller(symbol: Symbol)(using Context): Option[String] =
    if (symbol.isClass || symbol.is(Flags.Inline) || methods.exists(_.is(Flags.Inline))) None
    else if (symbol.is(Flags.Method) && symbol.owner.isClass) methodKeys.getOrElseUpdate(symbol, Keys.of(symbol))
    else user.flatMap(_.method)

  private def inlineKey(symbol: Symbol)(using Context): Option[String] =
    if (symbol.isAllOf(Flags.Inline | Flags.Method) && symbol.owner.isClass)
      methodKeys.getOrElseUpdate(symbol, Keys.of(symbol))
    else None

  private def innermostInline(using Context): Option[String] = methods.find(_.is(Flags.Inline)).flatMap(inlineKey(_))

  private def expander(using Context): Option[Use] =
    innermostInline.fold(user)(enclosing => owner.map(Use(_, Some(enclosing))))

  private def expansion(symbol: Symbol)(using Context): Unit =
    inlineKey(symbol).foreach(key => expander.foreach(symbols.expanded(key, _)))

  private def arguing(generic: tpd.TypeApply)(using Context): Unit =
    inlineKey(generic.fun.symbol).foreach { key =>
      expander.foreach { caller =>
        generic.args.flatMap(argument => ClassesNamed.of(argument.tpe)).flatMap(symbols.key(_)).distinct
          .foreach(symbols.argued(key, caller, _))
      }
    }

  // the callees run at compile time, so no bytecode reaches them
  private def splicing(splice: tpd.Splice)(using Context): Unit =
    innermostInline.foreach { key =>
      splice.expr.filterSubTrees(_.symbol.is(Flags.Method)).map(_.symbol).filter(_.owner.isClass).foreach { callee =>
        methodKeys.getOrElseUpdate(callee, Keys.of(callee)).foreach { method =>
          symbols.spliced(key, Use(Calls.qualified(callee.owner), Some(method)))
        }
      }
    }

  private lazy val tryClass = requiredClass("scala.util.Try")

  def traverse(tree: tpd.Tree)(using Context): Unit = {
    if (!synthetic.top) callSites.drop(tree, owner, innermostMethod)
    recorded(tree)
  }

  private def recorded(tree: tpd.Tree)(using Context): Unit = tree match {
    case imported: tpd.Import =>
      recorder.mention(importedSymbols(imported))
      val targets = importedSymbols(imported).flatMap(symbols.key(_))
      imports.top ++= targets: Unit
      symbols.link(owner, targets)
    case definition: tpd.MemberDef if definition.symbol.exists =>
      val symbol    = definition.symbol
      val enclosing = owner
      val node      = symbols.key(symbol).orElse(enclosing)
      definition match {
        case method: tpd.DefDef if symbol.name.is(InlineAccessorName) =>
          Calls.selected(method.rhs).map(_.symbol).filter(_.is(Flags.Method)).foreach(callSites.access(symbol, _))
        case _ => ()
      }
      if (symbol.isClass && ctx.platform.hasMainMethod(symbol) || symbol.hasAnnotation(defn.MainAnnot))
        node.foreach(symbols.root(_))
      if (symbols.framework(symbol)) node.foreach { holder =>
        symbols.root(holder)
        val entered = symbols.created(symbol) ++ Option.when(symbol.is(Flags.Method))(symbol)
        entered.flatMap(caller(_)).foreach(symbols.enter(holder, _))
      }
      if (node != enclosing) imports.foreach(symbols.link(node, _))
      dictionaries.declare(symbol)
      recorder.instance(symbol)
      recorder.enclosed(symbol)
      recorder.expose(symbol)
      affixes.declare(symbol)
      definition match {
        case typed @ tpd.TypeDef(_, template: tpd.Template) if symbol.isClass =>
          recorder.define(symbol, template)
          structure.define(symbol, typed, template)
          comparisons.define(symbol)
        case value: tpd.ValDef if symbol.is(Flags.Synthetic) && !symbol.owner.isClass =>
          callSites.bind(symbol, value.rhs)
        case value: tpd.ValDef if !symbol.owner.isClass && !symbol.isOneOf(Flags.Mutable | Flags.Lazy) =>
          callSites.local(symbol, value.rhs)
        case method: tpd.DefDef if symbol.name.is(DefaultGetterName) => callSites.default(symbol, method.rhs)
        case typed @ tpd.TypeDef(_, _) if symbol.isAliasType && !symbol.is(Flags.Opaque) =>
          recorder.member(symbol, typed)
          recorder.alias(symbol)
        case method: tpd.DefDef if !symbol.is(Flags.Synthetic) && !symbol.isConstructor =>
          recorder.body(symbol, method)
          recorder.precondition(symbol, method.rhs)
          recorder.signature(symbol, method.rhs)
          recorder.design(symbol, method.rhs)
          structure.group(symbol, method)
          recorder.member(symbol, method)
          affixes.define(symbol, method.rhs)
          inlineKey(symbol).foreach(symbols.inlined(_))
          if (symbol.owner.isClass) body(symbol, method.rhs, node)
        case value: tpd.ValDef if symbol.owner.isClass && !symbol.is(Flags.Synthetic) =>
          body(symbol, value.rhs, node)
          structure.group(symbol, value)
          recorder.initialiser(symbol, value)
          recorder.design(symbol, value.rhs)
          recorder.member(symbol, value)
        // A pattern definition keeps its authored right-hand side in a synthetic val.
        case value: tpd.ValDef if symbol.owner.isClass && value.rhs.span.exists && !value.rhs.span.isSynthetic =>
          body(symbol, value.rhs, node)
        case method: tpd.DefDef if symbol.isConstructor && !symbol.isPrimaryConstructor =>
          recorder.constructor(symbol, method, None)
        case _ => ()
      }
      val monadic = definition match {
        case method: tpd.DefDef => Recursion.loop(symbol, method.rhs, library)
        case _                  => false
      }
      pushing(synthetic, synthetic.top || symbol.isAllOf(Flags.SyntheticMethod) && !symbol.isAnonymousFunction) {
        pushing(owners, node) {
          pushing(uses, node.map(Use(_, caller(symbol)))) {
            pushing(methods, symbol) {
              val added = entered.add(symbol)
              try {
                symbol.annotations.foreach(annotation => traverse(annotation.tree))
                repeating(monadic, definition.span)(traverseChildren(tree))
                definition match {
                  case method: tpd.DefDef =>
                    timing.define(method)
                    instants.define(symbol, method.rhs)
                  case value: tpd.ValDef => instants.define(symbol, value.rhs)
                  case _                 => ()
                }
              } finally if (added) entered -= symbol: Unit
            }
          }
        }
      }
    case block: tpd.Block =>
      if (!synthetic.top) feeds.observe(block)
      // Local definitions are statements too, but discard nothing.
      if (!synthetic.top) block.stats.filterNot(_.isDef).foreach(callSites.discard(_, owner))
      pushing(imports, mutable.Set.empty[String])(traverseChildren(tree))
    case template: tpd.Template =>
      parents ++= template.parents
      pushing(imports, mutable.Set.empty[String])(traverseChildren(tree))
    case tpd.PackageDef(_, _) =>
      pushing(imports, mutable.Set.empty[String])(traverseChildren(tree))
    case _ =>
      tree match {
        // A call the code inverts with `!` is read as the opposite of what it gives, which every caller inverting says
        // the method itself is named as. A nullary `unary_!` is a select, not an application.
        case select: tpd.Select if select.name == nme.UNARY_! => callSites.negate(select.qualifier)
        case select: tpd.Select if select.name.toString == "get" && select.qualifier.tpe.widen.derivesFrom(tryClass) =>
          callSites.unwrap(select.qualifier)
        case tpd.Apply(tpd.Select(argument, name), Nil) if name == nme.UNARY_! => callSites.negate(argument)
        case application: tpd.Apply if !synthetic.top                          =>
          callSites.record(application, owner, entered, enclosingMethod, innermostMethod)
          dictionaries.observe(application, owner)
          reads.shown(application, user)
          reads.selected(application, user)
          reads.bounds(application).foreach(combining += _)
          feeds.observe(application)
          cases.observe(application, owner)
          affixes.strip(application, owner, innermostMethod, methods)
        case assignment: tpd.Assign                   => recorder.assign(assignment.lhs.symbol)
        case unapply: tpd.UnApply                     => recorder.matched(unapply, user)
        case generic: tpd.TypeApply if !synthetic.top =>
          callSites.instantiate(
            generic.fun.symbol,
            generic.args.map(_.tpe),
            clause(generic.fun),
            owner,
            innermostMethod
          )
        case closure: tpd.Closure if !closure.tpt.isEmpty =>
          owner.flatMap(symbols.described(_)).foreach(node =>
            dispatching.implement(
              closure.tpt.tpe.classSymbol,
              closure.meth.symbol,
              s"a lambda in ${node.name}",
              node.module
            )
          )
        // An inline body runs as the code of each expansion, where its receivers have their own types.
        case select: tpd.Select if looping.top && !synthetic.top && !methods.exists(_.is(Flags.Inline)) =>
          dispatching.record(
            select.symbol,
            enclosingMethod,
            owner,
            select.qualifier.tpe,
            settled(select.qualifier)
          )
        case splice: tpd.Splice => splicing(splice)
        case _                  => ()
      }
      tree match {
        case tpd.Ident(_) | tpd.Select(_, _) if !synthetic.top => callSites.invoke(tree, owner)
        case _                                                 => ()
      }
      symbols.refer(user, tree.symbol)
      expansion(tree.symbol)
      tree match {
        case generic: tpd.TypeApply => arguing(generic)
        case _                      => ()
      }
      fed = feeds.of(tree)
      read(tree)
      recorder.mention(tree)
      derivations.observe(tree)
      reads.compared(derivations.compared(tree), user)
      structure.observe(tree, owner)
      val keys = reads.keyed(tree.tpe, user)
      if (!synthetic.top) {
        comparisons.observe(tree, owner)
        comparisons.keyed(keys, tree, owner)
        callSites.observeComparison(tree, owner)
        timing.observe(tree, owner, innermostMethod)
        instants.observe(tree, owner, innermostMethod)
      }
      tree match {
        case select: tpd.Select => reads.rendered(select, user)
        case _                  => ()
      }
      parent = parents.contains(tree)
      types.traverse(tree.tpe)
      parent = false
      fed = Set.empty
      children(tree)
  }

  // A pass of a monadic loop runs the whole body of the method, parameters included.
  private def repeating(monadic: Boolean, extent: Span)(body: => Unit): Unit =
    pushing(looping, looping.top || monadic)(pushing(loops, if (monadic) extent else loops.top)(body))

  // The type clauses already applied in `function`, which is the index of the clause its application fills.
  private def clause(function: tpd.Tree): Int = function match {
    case tpd.Apply(inner, _)     => clause(inner)
    case tpd.TypeApply(inner, _) => clause(inner) + 1
    case _                       => 0
  }

  // While bodies and the function arguments of collection traversals run once per iteration.
  private def children(tree: tpd.Tree)(using Context): Unit = tree match {
    case tpd.WhileDo(condition, body) =>
      pushing(loops, tree.span) {
        pushing(looping, value = true) {
          traverse(condition)
          traverse(body)
        }
      }
    case tpd.Apply(function, arguments)
        if Calls.selected(function).exists(select => library.traversal(select.qualifier.tpe)) =>
      traverse(function)
      arguments.foreach { argument =>
        val lambda = Calls.lambda(argument).isDefined
        pushing(loops, if (lambda) argument.span else loops.top) {
          pushing(looping, looping.top || lambda)(traverse(argument))
        }
      }
    case _ => traverseChildren(tree)
  }

  // A receiver that is the same on every iteration of the innermost loop: this, or a value defined outside the loop
  // that nothing reassigns, or a stable path from one.
  private def settled(receiver: tpd.Tree)(using Context): Boolean = Calls.peel(receiver) match {
    case tpd.This(_)          => true
    case reference: tpd.Ident =>
      val symbol = reference.symbol
      symbol.isTerm && !symbol.isOneOf(Flags.Mutable | Flags.Method) && symbol.span.exists &&
      !loops.top.contains(symbol.span)
    case select: tpd.Select => select.symbol.isStableMember && !select.symbol.is(Flags.Mutable) &&
      settled(select.qualifier)
    case _ => false
  }

  private def body(symbol: Symbol, tree: tpd.Tree, node: Option[String])(using Context): Unit =
    node.flatMap(symbols.described(_)).foreach(info =>
      if (!tree.isEmpty && !symbols.suppressions(symbol).exists(id => id == "*" || id == Finding.Rule.DuplicateCode.id))
        fragments.add(tree, info.name, info.test, symbol, family(symbol), specialising(symbol, tree))
    )

  // The overloads, or methods named alike but for a width, that a method belongs to: those that take parameters of
  // different types, one per width, as numbered-family asks for.
  private def family(symbol: Symbol)(using Context): String = {
    val owner = symbol.owner
    if (symbol.is(Flags.Method) && owner.isClass) {
      val name  = Finding.numberless(symbol.name.toString)
      val alike = methodsOf.getOrElseUpdate(
        owner,
        owner.info.decls.toList.filter(_.is(Flags.Method)).groupBy(member => Finding.numberless(member.name.toString))
      ).getOrElse(name, Nil)
      if (alike.sizeIs > 1 && alike.map(_.info.firstParamTypes.map(_.show)).distinct.size > 1)
        s"${owner.fullName}.$name"
      else ""
    } else ""
  }

  // An inline method that expands inline methods on literals specialises them, as staged code does.
  private def specialising(symbol: Symbol, body: tpd.Tree)(using Context): Boolean =
    symbol.is(Flags.Inline) && body.existsSubTree {
      case application: tpd.Apply =>
        application.fun.symbol.is(Flags.Inline) && application.args.exists(argument =>
          Calls.peel(argument) match {
            case tpd.Literal(_) => true
            case _              => false
          }
        )
      case _ => false
    }

  private def importedSymbols(imported: tpd.Import): List[Symbol] =
    imported.expr.symbol ::
      (for {
        selector <- imported.selectors if !selector.isWildcard
        name     <- List(selector.name.toTermName, selector.name.toTypeName)
        member   <- imported.expr.tpe.member(name).alternatives
      } yield member.symbol)
}
