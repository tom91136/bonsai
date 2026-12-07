package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.TypeError
import dotty.tools.dotc.core.Types.AndType
import dotty.tools.dotc.core.Types.AppliedType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeRef
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

/** The type tests the private `Any` helpers of a unit make, the rows its callers pass, and how values reach the
  * helpers. A method with an `Any` or `Product` parameter has its call sites recorded wherever the build calls it, so
  * that the rules can join what one unit sees of a call with what another sees of its definition.
  */
private[analysis] class TypeTestObserver(symbols: Symbols, lines: Lines)(using Context) {
  import symbols.*

  private val declared = mutable.ArrayBuffer.empty[TypeTests.Method]
  private val rows     = mutable.ArrayBuffer.empty[TypeTests.Row]
  private val sites    = mutable.ArrayBuffer.empty[TypeTests.Site]
  private val sinks    = mutable.ArrayBuffer.empty[TypeTests.Sink]

  def model: TypeTests.Model = TypeTests.Model(declared.toVector, rows.toVector, sites.toVector, sinks.toVector)

  def observe(tree: tpd.Tree): Unit = walk(tree, Env.empty)

  private object Env {
    val empty: Env = Env(Map.empty)
  }

  private case class Env(values: Map[Symbol, TypeTests.Origin])

  private val Transforming = Set("map", "foreach")
  private val MaxDepth     = 8

  // A primitive's Product field is boxed, so a type test for either spelling matches the same value.
  private val Boxed = Map(
    "java.lang.Boolean"       -> "scala.Boolean",
    "java.lang.Byte"          -> "scala.Byte",
    "java.lang.Character"     -> "scala.Char",
    "java.lang.Double"        -> "scala.Double",
    "java.lang.Float"         -> "scala.Float",
    "java.lang.Integer"       -> "scala.Int",
    "java.lang.Long"          -> "scala.Long",
    "java.lang.Short"         -> "scala.Short",
    "scala.runtime.BoxedUnit" -> "scala.Unit"
  )

  private def walk(tree: tpd.Tree, env: Env): Unit = tree match {
    case definition: tpd.DefDef =>
      declare(definition)
      val method  = definition.symbol
      val sources = Calls.termClauses(method).flatten.collect {
        case parameter if isAny(parameter) => parameter -> TypeTests.Origin.Derived(keyOf(method))
      }.toMap
      val inside = Env(env.values ++ sources)
      subtrees(definition).foreach(walk(_, inside))
    case application: tpd.Apply =>
      applied(application, env)
    case tpd.Match(selector, cases) =>
      val source  = env.values.get(Calls.peel(selector).symbol)
      val derived = source.fold(env)(origin => Env(env.values ++ typedBinds(cases).map(_ -> origin)))
      walk(selector, env)
      cases.foreach { branch =>
        walk(branch.guard, derived)
        walk(branch.body, derived)
      }
    case ident: tpd.Ident =>
      escaped(ident.symbol)
    case select: tpd.Select =>
      escaped(select.symbol)
      walk(select.qualifier, env)
    case other =>
      subtrees(other).foreach(walk(_, env))
  }

  private def applied(application: tpd.Apply, env: Env): Unit = {
    val function  = Calls.spine(application).function
    val callee    = function.symbol
    val arguments = Calls.arguments(application)
    watched(callee).foreach(parameters => record(callee, parameters, arguments, env))
    Calls.selected(function).foreach(select => walk(select.qualifier, env))
    iterated(application, env) match {
      case Some((origin, definition)) =>
        val parameter = definition.termParamss.flatten.headOption.map(_.symbol)
        parameter.foreach(symbol => walk(definition.rhs, Env(env.values + (symbol -> origin))))
      case None =>
        arguments.foreach(walk(_, env))
    }
  }

  private def iterated(application: tpd.Apply, env: Env): Option[(TypeTests.Origin, tpd.DefDef)] =
    Calls.selected(application.fun) match {
      case Some(select) if Transforming(select.name.toString) =>
        val origin = Calls.peel(select.qualifier) match {
          case iterator: tpd.Select if iterator.name.toString == "productIterator" =>
            product(iterator.qualifier).map((symbol, index) =>
              TypeTests.Origin.Element(keyOf(symbol.owner), index)
            )
          case reference: tpd.Ident =>
            env.values.get(reference.symbol).filter(_ => reference.tpe.widenDealias.derivesFrom(defn.OptionClass))
          case _ => None
        }
        for {
          found      <- origin
          argument   <- application.args.headOption
          definition <- Calls.lambda(argument)
          if definition.termParamss.flatten.sizeIs == 1
        } yield (found, definition)
      case _ => None
    }

  private def declare(definition: tpd.DefDef): Unit = {
    val method = definition.symbol
    if (Symbols.declared(method) && !definition.rhs.isEmpty && !method.is(Flags.Inline)) {
      val parameters = Calls.termClauses(method).flatten
      if (parameters.exists(parameter => isAny(parameter) || isProduct(parameter)))
        key(method).foreach { node =>
          sinks += TypeTests.Sink(keyOf(method), node, exported(method)): Unit
        }
      if (method.is(Flags.Private) && parameters.sizeIs == 1 && parameters.exists(parameter => isAny(parameter))) {
        val tests = matches(definition.rhs, parameters.head).flatMap(branch => tested(branch.pat))
        if (tests.nonEmpty)
          key(method).foreach { node =>
            declared += TypeTests.Method(
              keyOf(method),
              node,
              Finding.short(methodName(method, fieldsOf(method))),
              tests,
              exported(method),
              lineOf(method),
              suppressions(method)
            ): Unit
          }
      }
    }
  }

  /** The matches of a method's body whose selector is its `Any` parameter, and the matches inside their branches. */
  private def matches(tree: tpd.Tree, parameter: Symbol): Vector[tpd.CaseDef] = tree match {
    case tpd.Match(selector, cases) if Calls.peel(selector).symbol == parameter =>
      cases.toVector ++ cases.toVector.flatMap(branch => matches(branch.body, parameter))
    case other => subtrees(other).toVector.flatMap(matches(_, parameter))
  }

  private def tested(pattern: tpd.Tree): Vector[TypeTests.Test] = pattern match {
    case typed: tpd.Typed =>
      closed(typed.tpe).toVector.flatMap(leaves =>
        Option.when(leaves.nonEmpty)(
          TypeTests.Test(Finding.simple(qualifiedName(typed.tpe.typeSymbol)), lines.line(typed.sourcePos), leaves)
        )
      )
    case tpd.Alternative(alternatives) => alternatives.toVector.flatMap(tested(_))
    case tpd.Bind(_, inner)            => tested(inner)
    case _                             => Vector.empty
  }

  private def typedBinds(cases: List[tpd.CaseDef]): Set[Symbol] =
    cases.flatMap(branch => typedBinds(branch.pat)).toSet

  private def typedBinds(pattern: tpd.Tree): Set[Symbol] = pattern match {
    case typed: tpd.Typed =>
      typed.expr match {
        case bind: tpd.Bind                          => Set(bind.symbol)
        case tpd.Ident(name) if name == nme.WILDCARD => Set.empty
        case _                                       => Set.empty
      }
    case bind: tpd.Bind =>
      bind.body match {
        case tpd.Typed(_, _) => Set(bind.symbol)
        case _               => Set.empty
      }
    case tpd.Alternative(alternatives) => alternatives.flatMap(alternative => typedBinds(alternative)).toSet
    case _                             => Set.empty
  }

  private def record(
      callee: Symbol,
      parameters: Vector[(Symbol, Int)],
      arguments: List[tpd.Tree],
      env: Env
  ): Unit = key(callee).foreach { _ =>
    val method = keyOf(callee)
    val named  = arguments.exists(_.isInstanceOf[tpd.NamedArg])
    val values = arguments.toVector
    parameters.foreach { (_, index) =>
      val source =
        if (named) TypeTests.Origin.Unknown
        else values.lift(index).fold(TypeTests.Origin.Unknown)(origin(_, env))
      sites += TypeTests.Site(method, index, source): Unit
    }
  }

  private def origin(argument: tpd.Tree, env: Env): TypeTests.Origin = {
    val value = Calls.peel(argument)
    element(value)
      .orElse(env.values.get(value.symbol))
      .orElse(named(value))
      .orElse(parameter(value).map((symbol, index) => TypeTests.Origin.Parameter(keyOf(symbol.owner), index)))
      .getOrElse(TypeTests.Origin.Unknown)
  }

  /** A row whose type and fields the rule can name, recorded for the findings that join the units. */
  private def named(tree: tpd.Tree): Option[TypeTests.Origin] =
    row(tree).map { found =>
      rows += found: Unit
      TypeTests.Origin.Rows(found.name)
    }

  /** The `productElement` of a `Product` parameter, whose value is an element of that product. */
  private def element(tree: tpd.Tree): Option[TypeTests.Origin] = tree match {
    case application: tpd.Apply if application.args.sizeIs == 1 =>
      Calls.selected(application.fun) match {
        case Some(select) if select.name.toString == "productElement" =>
          product(select.qualifier).map((symbol, index) => TypeTests.Origin.Element(keyOf(symbol.owner), index))
        case _ => None
      }
    case _ => None
  }

  private def escaped(symbol: Symbol): Unit =
    if (symbol.exists && symbol.is(Flags.Method) && !symbol.isConstructor)
      watched(symbol).foreach { parameters =>
        key(symbol).foreach { _ =>
          val method = keyOf(symbol)
          parameters.foreach((_, index) => sites += TypeTests.Site(method, index, TypeTests.Origin.Unknown): Unit)
        }
      }

  private def watched(method: Symbol): Option[Vector[(Symbol, Int)]] =
    Option.when(method.exists && method.is(Flags.Method) && !method.isConstructor) {
      Calls.termClauses(method).flatten.zipWithIndex
        .filter((parameter, _) => isAny(parameter) || isProduct(parameter)).toVector
    }.filter(_.nonEmpty)

  private def parameter(tree: tpd.Tree): Option[(Symbol, Int)] = tree match {
    case reference: tpd.Ident =>
      val symbol = reference.symbol
      Option.when(symbol.exists && symbol.owner.is(Flags.Method)) {
        Calls.termClauses(symbol.owner).flatten.zipWithIndex.collectFirst {
          case (parameter, index) if parameter eq symbol => index
        }.map(index => symbol -> index)
      }.flatten
    case _ => None
  }

  private def product(tree: tpd.Tree): Option[(Symbol, Int)] =
    parameter(Calls.peel(tree)).filter((symbol, _) => symbol.info.widenDealias.derivesFrom(defn.ProductClass))

  private def row(tree: tpd.Tree): Option[TypeTests.Row] = {
    val tpe = tree.tpe.widenDealias
    val cls = tpe.classSymbol
    if (!cls.exists || !cls.is(Flags.CaseClass)) None
    else {
      val fields = cls.caseAccessors.map(accessor => atoms(tpe.memberInfo(accessor)))
      if (fields.exists(_.isEmpty)) None
      else Some(TypeTests.Row(tpe.show, Finding.simple(qualifiedName(cls)), fields.flatten.flatten.distinct.toVector))
    }
  }

  /** The classes a type names, itself and its type arguments, or nothing when one of them has no class. */
  private def atoms(tpe: Type, depth: Int = 0): Option[Vector[TypeTests.Atom]] =
    if (depth > MaxDepth) None
    else
      try {
        val widened = tpe.widenDealias
        widened match {
          case AppliedType(_, arguments) =>
            atom(widened).flatMap { head =>
              arguments.foldLeft(Option(Vector(head))) { (all, argument) =>
                all.flatMap(found => atoms(argument, depth + 1).map(found ++ _))
              }
            }
          case _ => atom(widened).map(Vector(_))
        }
      } catch { case _: TypeError => None }

  private def atom(tpe: Type): Option[TypeTests.Atom] =
    tpe match {
      case TypeRef(_, _) | AppliedType(_, _) =>
        val symbol = tpe.typeSymbol
        if (!symbol.exists || !symbol.isClass) None
        else {
          val declared = Calls.qualified(symbol)
          val name     = canonical(declared)
          val boxed    = Option.when(Boxed.contains(declared))("scala.AnyVal")
          val bases    = symbol.asClass.baseClasses.map(base => canonical(Calls.qualified(base))).toSet ++ boxed + name
          Option.when(bases.nonEmpty)(TypeTests.Atom(name, bases))
        }
      case _ => None
    }

  private def canonical(name: String): String = Boxed.getOrElse(name, name)

  /** The runtime types of a type that is final, a module, or a sealed hierarchy all of whose leaves are, or nothing. */
  private def closed(tpe: Type, depth: Int = 0): Option[Vector[TypeTests.Atom]] =
    if (depth > MaxDepth) None
    else
      try {
        val widened = tpe.widenDealias
        widened match {
          case AppliedType(_, _) => None
          case TypeRef(_, _)     =>
            val symbol = widened.typeSymbol
            if (!symbol.exists || !symbol.isClass) None
            else if (symbol.is(Flags.Final) || symbol.is(Flags.ModuleClass)) atom(widened).map(Vector(_))
            else if (symbol.is(Flags.Sealed) || symbol.is(Flags.Enum)) leaves(symbol.children, depth)
            else None
          case _ => None
        }
      } catch { case _: TypeError => None }

  private def leaves(children: List[Symbol], depth: Int): Option[Vector[TypeTests.Atom]] =
    if (children.isEmpty) None
    else
      children.foldLeft(Option(Vector.empty[TypeTests.Atom])) { (all, child) =>
        all.flatMap(found => childLeaves(child, depth + 1).map(found ++ _))
      }

  private def childLeaves(child: Symbol, depth: Int): Option[Vector[TypeTests.Atom]] =
    if (child.isClass) closed(child.typeRef, depth)
    else if (child.isTerm) singleton(child)
    else None

  /** A singleton enum value or case object, whose declared type names every class its value derives from. */
  private def singleton(child: Symbol): Option[Vector[TypeTests.Atom]] = {
    val atoms = components(child.info.widenDealias).map(part => atom(part))
    if (atoms.exists(_.isEmpty)) None
    else {
      val bases = atoms.flatten.flatMap(found => found.bases).toSet
      Option.when(bases.nonEmpty)(Vector(TypeTests.Atom(Calls.qualified(child), bases)))
    }
  }

  private def components(tpe: Type): Vector[Type] = tpe match {
    case AndType(left, right) => components(left) ++ components(right)
    case other                => Vector(other)
  }

  private def keyOf(method: Symbol): String = methodKey(method, fieldsOf(method))

  private def isAny(parameter: Symbol): Boolean = parameter.info.widenDealias.isRef(defn.AnyClass)

  private def isProduct(parameter: Symbol): Boolean = parameter.info.widenDealias.isRef(defn.ProductClass)

  private def subtrees(tree: tpd.Tree): List[tpd.Tree] = children.of(tree)

  private val children = Children()
}
