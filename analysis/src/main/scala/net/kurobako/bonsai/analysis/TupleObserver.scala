package net.kurobako.bonsai.analysis

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.TreeOps
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.Symbols.NoSymbol
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.TypeError
import dotty.tools.dotc.core.Types.ExprType
import dotty.tools.dotc.core.Types.Type
import dotty.tools.dotc.core.Types.TypeTraverser
import net.kurobako.bonsai.lifting.*
import scala.annotation.tailrec
import scala.collection.mutable

// The tuple results of the methods of the build, and the elements of each that the code calling them reads.
//
// A call site reads a tuple whole when it passes it to anything the analysis does not follow, so the site leaves the
// method's tuple opaque and no element of it is reported. The calls the analysis follows are a selection of an
// element, a pattern that destructures the tuple, the body of a `map` or `flatMap` over the value, and the value an
// effect forwards with `>>`, `*>`, `productR`, `<*` or `productL`.
private class TupleObserver(symbols: Symbols)(using Context) {
  import symbols.*

  private val declared = mutable.ArrayBuffer.empty[Tuples.Method]
  private val recorded = mutable.ArrayBuffer.empty[Tuples.Site]
  private val shapes   = mutable.HashMap.empty[Symbol, Option[Tuples.Shape]]
  private val children = Children()
  private val whole    = mutable.Set.empty[Symbol]

  private val wrapperSelected = mutable.Map.empty[Symbol, Int]
  private val wrapperEscaped  = mutable.Set.empty[Symbol]
  private val wrapperMatched  = mutable.Set.empty[Symbol]
  private val wrapperArgued   = mutable.Set.empty[Symbol]
  private val wrapperMethods  = mutable.Map.empty[Symbol, mutable.Set[String]]
  private val wrapperShapes   = mutable.HashMap.empty[Symbol, Option[(String, String)]]

  def model: Tuples.Model = {
    val wrappers =
      (wrapperSelected.keySet ++ wrapperEscaped ++ wrapperMatched ++ wrapperArgued ++ wrapperMethods.keySet)
        .toVector.flatMap { cls =>
          wrapperShape(cls).flatMap { (field, fieldType) =>
            nodeOf(cls).map { node =>
              Tuples.Wrapper(
                qualifiedName(cls),
                node.name,
                field,
                fieldType,
                wrapperSelected.getOrElse(cls, 0),
                wrapperEscaped(cls),
                wrapperMatched(cls),
                wrapperArgued(cls),
                wrapperMethods.getOrElse(cls, mutable.Set.empty).toSet,
                plain(cls)
              )
            }
          }
        }
    Tuples.Model(declared.toVector, recorded.toVector, wrappers)
  }

  def observe(tree: tpd.Tree)(using Context): Unit = walk(tree, Reading.Dropped, Env.empty, test = false)

  private enum Reading {
    case Whole
    case Dropped
    case Slots(indices: Set[Int])
    case Wrapped(indices: Option[Set[Int]])
  }

  private object Env {
    def empty: Env = Env(Map.empty)
  }

  // `quiet` inside code the compiler generated for a case class, whose whole-value operations say nothing of the
  // wrapper's users.
  private case class Env(slots: Map[Symbol, mutable.Set[Int]], quiet: Boolean = false)

  private def declaration(definition: tpd.DefDef)(using Context): Unit = {
    val method = definition.symbol
    if (
      Symbols.declared(method) && (!definition.rhs.isEmpty || method.is(Flags.Deferred)) &&
      !method.allOverriddenSymbols.hasNext && !Symbols.facade(method.enclosingClass)
    ) resultShape(method.info.finalResultType).foreach { shape =>
      key(method).foreach { node =>
        val fields = fieldsOf(method)
        val builds = shape match {
          case Tuples.Fields(_, _, _) =>
            definition.rhs.isEmpty ||
            resultFields(method.info.finalResultType).exists((_, cls) => constructs(definition.rhs, cls))
          case _ => true
        }
        declared += Tuples.Method(
          key = methodKey(method, fields),
          node = node,
          name = Finding.short(methodName(method, fields)),
          shape = shape,
          exported = exported(method),
          line = lineOf(method),
          suppressed = suppressions(method),
          builds = builds
        ): Unit
      }
    }
  }

  // The case class a result type is, with the wrapper around it, where the build declares the class.
  private def resultFields(tpe: Type)(using Context): Option[(Option[String], Symbol)] =
    Tuples.unwrapped(tpe).flatMap { case Tuples.Unwrapped(wrapper, inner) =>
      val cls = inner.classSymbol
      Option.when(cls.exists && output(cls).isDefined && cls.is(Flags.CaseClass) && !cls.is(Flags.ModuleClass))(
        (wrapper, cls)
      )
    }

  // The tuple or case-class result of a method, where the case class is one the build declares.
  private def resultShape(tpe: Type)(using Context): Option[Tuples.Shape] =
    Tuples.shape(tpe).orElse(resultFields(tpe).map { (wrapper, cls) =>
      val byName = cls.info.decls.filter(_.is(Flags.ParamAccessor)).toVector.map(accessor =>
        accessor.name.toString -> accessor
      ).toMap
      val fields = fieldsOf(cls).map(field =>
        Tuples.Field(field.name, byName.get(field.name).flatMap(accessor => key(accessor)))
      )
      Tuples.Fields(wrapper, qualifiedName(cls), fields)
    })

  private def shapeOf(method: Symbol)(using Context): Option[Tuples.Shape] = shapes.getOrElseUpdate(
    method,
    Option.when(
      method.is(Flags.Method) && !method.isConstructor &&
        !method.isOneOf(Flags.Synthetic | Flags.ParamAccessor | Flags.Accessor) && output(method).isDefined
    )(resultShape(method.info.finalResultType)).flatten
  )

  private def record(tree: tpd.Tree, reading: Reading, test: Boolean)(using Context): Unit =
    if (!test) shapeOf(tree.symbol).foreach { shape =>
      val fields = fieldsOf(tree.symbol)
      recorded += Tuples.Site(methodKey(tree.symbol, fields), read(shape, reading)): Unit
    }

  private def read(shape: Tuples.Shape, reading: Reading): Option[Set[Int]] =
    if (shape.wrapper.isEmpty) reading match {
      case Reading.Whole        => None
      case Reading.Dropped      => Some(Set.empty)
      case Reading.Slots(found) => Some(found)
      case Reading.Wrapped(_)   => None
    }
    else reading match {
      case Reading.Whole          => None
      case Reading.Dropped        => Some(Set.empty)
      case Reading.Wrapped(found) => found
      case Reading.Slots(_)       => None
    }

  private def bind(symbol: Symbol, reading: Reading, env: Env): Unit = reading match {
    case Reading.Dropped        => ()
    case Reading.Slots(indices) => env.slots(symbol) ++= indices: Unit
    case _                      => whole += symbol: Unit
  }

  private def walk(tree: tpd.Tree, reading: Reading, env: Env, test: Boolean)(using Context): Unit = {
    wrapper(tree, reading, env)
    tree match {
      case definition: tpd.DefDef =>
        declaration(definition)
        val inside = nodeOf(definition.symbol).fold(test)(_.test)
        if (!env.quiet) {
          val method = definition.symbol
          if (Symbols.declared(method))
            mentioned(method.info).foreach(cls =>
              wrapperMethods.getOrElseUpdate(cls, mutable.Set.empty) += qualifiedName(method)
            )
          else if (method.is(Flags.ParamAccessor) && method.owner.is(Flags.CaseClass))
            mentioned(method.info).foreach(cls =>
              wrapperMethods.getOrElseUpdate(cls, mutable.Set.empty) += qualifiedName(method.owner)
            )
        }
        val quiet = env.quiet || generated(definition.symbol)
        subtrees(definition).foreach(walk(_, Reading.Whole, env.copy(quiet = quiet), inside))
      case value: tpd.ValDef =>
        val inside = nodeOf(value.symbol).fold(test)(_.test)
        if (!env.quiet) {
          if (value.symbol.is(Flags.Given))
            mentioned(value.symbol.info).foreach(cls => wrapperArgued += cls)
          else if (value.symbol.is(Flags.ParamAccessor) && value.symbol.owner.is(Flags.CaseClass))
            mentioned(value.symbol.info).foreach(cls =>
              wrapperMethods.getOrElseUpdate(cls, mutable.Set.empty) += qualifiedName(value.symbol.owner)
            )
        }
        subtrees(value).foreach(walk(_, Reading.Whole, env, inside))
      case definition: tpd.TypeDef =>
        val inside = nodeOf(definition.symbol).fold(test)(_.test)
        subtrees(definition).foreach(walk(_, Reading.Whole, env, inside))
      case application: tpd.Apply =>
        record(application, reading, test)
        applied(application, reading, env, test)
      case select: tpd.Select =>
        if (tupleAccessor(select) && isTuple(select.qualifier.tpe))
          walk(select.qualifier, Reading.Slots(Set(accessorIndex(select))), env, test)
        else fieldSelected(select) match {
          case Some(index) => walk(select.qualifier, Reading.Slots(Set(index)), env, test)
          case None        =>
            referenced(select, reading, test)
            walk(select.qualifier, Reading.Whole, env, test)
        }
      case ident: tpd.Ident =>
        if (env.slots.contains(ident.symbol)) bind(ident.symbol, reading, env)
        else referenced(ident, reading, test)
      case block: tpd.Block =>
        block.stats.foreach(walk(_, Reading.Dropped, env, test))
        walk(block.expr, reading, env, test)
      case tpd.If(condition, thenp, elsep) =>
        walk(condition, Reading.Dropped, env, test)
        walk(thenp, reading, env, test)
        walk(elsep, reading, env, test)
      case tpd.Try(block, cases, finalizer) =>
        walk(block, reading, env, test)
        branches(cases, reading, env, test)
        walk(finalizer, Reading.Dropped, env, test)
      case tpd.Match(selector, cases) =>
        if (!env.quiet) witnessed(selector, cases)
        walk(selector, selectorReading(selector, cases), env, test)
        branches(cases, reading, env, test)
      case generic: tpd.TypeApply =>
        if (!env.quiet && output(generic.fun.symbol).isEmpty)
          generic.args.foreach(argument => mentioned(argument.tpe).foreach(cls => wrapperArgued += cls))
        subtrees(generic).foreach(walk(_, Reading.Whole, env, test))
      case tpd.Typed(expression, _)               => walk(expression, reading, env, test)
      case tpd.NamedArg(_, argument)              => walk(argument, reading, env, test)
      case tpd.Inlined(call, bindings, expansion) =>
        walk(call, Reading.Whole, env, test)
        bindings.foreach(walk(_, Reading.Whole, env, test))
        walk(expansion, reading, env, test)
      case other =>
        subtrees(other).foreach(walk(_, Reading.Whole, env, test))
    }
  }

  private def subtrees(tree: tpd.Tree): List[tpd.Tree] = children.of(tree)

  private def applied(application: tpd.Apply, reading: Reading, env: Env, test: Boolean)(using Context): Unit =
    Calls.selected(application.fun) match {
      case Some(select) if application.args.sizeIs == 1 && ForwardingRight(select.name.toString) =>
        walk(select.qualifier, Reading.Dropped, env, test)
        walk(application.args.head, reading, env, test)
      case Some(select) if application.args.sizeIs == 1 && ForwardingLeft(select.name.toString) =>
        walk(select.qualifier, reading, env, test)
        walk(application.args.head, Reading.Dropped, env, test)
      case Some(select) if application.args.sizeIs == 1 && Transforming(select.name.toString) =>
        val found = lambdaReads(application.args.head, reading, env, test)
        walk(select.qualifier, Reading.Wrapped(found), env, test)
      case _ =>
        reference(application.fun, env, test)
        application.args.foreach(walk(_, Reading.Whole, env, test))
    }

  @tailrec
  private def reference(tree: tpd.Tree, env: Env, test: Boolean)(using Context): Unit = tree match {
    case tpd.TypeApply(inner, _)     => reference(inner, env, test)
    case tpd.Apply(inner, arguments) =>
      arguments.foreach(walk(_, Reading.Whole, env, test))
      reference(inner, env, test)
    case select: tpd.Select => walk(select.qualifier, Reading.Whole, env, test)
    case tpd.Ident(_)       => ()
    case other              => walk(other, Reading.Whole, env, test)
  }

  private def branches(cases: List[tpd.CaseDef], reading: Reading, env: Env, test: Boolean)(using
      Context
  ): Unit =
    cases.foreach { branch =>
      walk(branch.pat, Reading.Whole, env.copy(quiet = true), test)
      walk(branch.guard, Reading.Dropped, env, test)
      walk(branch.body, reading, env, test)
    }

  private def referenced(tree: tpd.Tree, reading: Reading, test: Boolean)(using Context): Unit = {
    val method = tree.symbol
    if (tree.isTerm && method.exists && method.is(Flags.Method) && shapeOf(method).isDefined)
      record(tree, if (method.info.isInstanceOf[ExprType]) reading else Reading.Whole, test)
  }

  private def lambdaReads(tree: tpd.Tree, reading: Reading, env: Env, test: Boolean)(using
      Context
  ): Option[Set[Int]] =
    Calls.lambda(tree) match {
      case Some(definition) =>
        val slots      = mutable.Set.empty[Int]
        val parameters = definition.termParamss.flatten.map(_.symbol)
        val bounds     = parameters.filter(parameter => tracked(parameter.info))
        val bound      = Env(env.slots ++ bounds.map(_ -> slots))
        walk(definition.rhs, reading, bound, test)
        if (bounds.isEmpty && parameters.nonEmpty) None
        else Option.unless(bounds.exists(whole))(slots.toSet)
      case None =>
        walk(tree, Reading.Whole, env, test)
        None
    }

  private def selectorReading(selector: tpd.Tree, cases: List[tpd.CaseDef])(using Context): Reading =
    if (!isTuple(selector.tpe)) Reading.Whole
    else {
      val arity = tupleArity(selector.tpe)
      val found = cases.map(branch => tuplePattern(branch.pat, arity))
      if (found.forall(_.isDefined)) Reading.Slots(found.flatten.flatten.toSet) else Reading.Whole
    }

  private def tuplePattern(pattern: tpd.Tree, arity: Int)(using Context): Option[Set[Int]] = pattern match {
    case tpd.UnApply(function, _, patterns) if patterns.sizeIs == arity && tupleUnapply(function) =>
      Some(patterns.zipWithIndex.collect { case (part, index) if binds(part) => index }.toSet)
    case tpd.Typed(inner, _)                     => tuplePattern(inner, arity)
    case tpd.Ident(name) if name == nme.WILDCARD => Some(Set.empty)
    case tpd.Alternative(alternatives)           =>
      val found = alternatives.map(tuplePattern(_, arity))
      if (found.forall(_.isDefined)) Some(found.flatten.flatten.toSet) else None
    case _ => None
  }

  private def binds(pattern: tpd.Tree)(using Context): Boolean = pattern match {
    case tpd.Bind(_, _)            => true
    case tpd.Typed(inner, _)       => binds(inner)
    case tpd.UnApply(_, _, parts)  => parts.exists(binds(_))
    case tpd.Alternative(patterns) => patterns.exists(binds(_))
    case _                         => false
  }

  private def tupleUnapply(function: tpd.Tree)(using Context): Boolean = {
    val method = function.symbol
    method.exists && method.name.toString == "unapply" && TupleName.matches(Calls.qualified(method.owner))
  }

  private def tupleAccessor(select: tpd.Select)(using Context): Boolean =
    Accessor.matches(select.name.toString) && accessorIndex(select) < tupleArity(select.qualifier.tpe)

  // The field of a case class the build declares that a select reads, by its position among the class's fields.
  private def fieldSelected(select: tpd.Select)(using Context): Option[Int] = {
    val owner = select.qualifier.tpe.widenDealias.classSymbol
    if (owner.exists && output(owner).isDefined && owner.is(Flags.CaseClass)) {
      val index = fieldsOf(owner).indexWhere(_.name == select.name.toString)
      Option.when(index >= 0)(index)
    } else None
  }

  // A value whose parts the walk follows: a tuple's elements, or a case class's fields.
  private def tracked(tpe: Type)(using Context): Boolean = isTuple(tpe) || {
    val cls = tpe.widenDealias.classSymbol
    cls.exists && output(cls).isDefined && cls.is(Flags.CaseClass) && !cls.is(Flags.ModuleClass)
  }

  private def classOf(tpe: Type)(using Context): Symbol =
    try tpe.widen.classSymbol
    catch { case _: TypeError => NoSymbol }

  // The one field of a case class of the build, by name and by the name of its type.
  private def wrapperShape(cls: Symbol)(using Context): Option[(String, String)] = wrapperShapes.getOrElseUpdate(
    cls,
    Option.when(
      cls.exists && output(cls).isDefined && cls.is(Flags.CaseClass) && !cls.is(Flags.ModuleClass) &&
        fieldsOf(cls).sizeIs == 1
    ) {
      val field = fieldsOf(cls).head.name
      val tpe   = Calls.constructorParameters(cls).headOption.fold(defn.AnyClass.typeRef)(_.info.finalResultType)
      (field, tpe.widenDealias.typeSymbol.name.toString)
    }
  )

  // Records how a value of a one-field case class is read: its field selected, or the value used some other way.
  private def wrapper(tree: tpd.Tree, reading: Reading, env: Env)(using Context): Unit =
    if (!env.quiet && tree.isTerm) {
      val cls = classOf(tree.tpe)
      wrapperShape(cls).foreach { _ =>
        if (!construction(tree, cls)) reading match {
          case Reading.Slots(indices) if indices == Set(0) =>
            wrapperSelected(cls) = wrapperSelected.getOrElse(cls, 0) + 1
          case Reading.Dropped => ()
          case _               => wrapperEscaped += cls
        }
      }
    }

  // A value the class itself builds, which says nothing of how its users read it.
  private def construction(tree: tpd.Tree, cls: Symbol)(using Context): Boolean = tree match {
    case tpd.New(tpt)           => tpt.tpe.classSymbol == cls
    case application: tpd.Apply =>
      val callee = Calls.peel(application.fun).symbol
      callee.exists && (
        callee.isPrimaryConstructor && callee.owner == cls ||
          callee.is(Flags.Synthetic) && callee.name == nme.apply && callee.owner == cls.companionModule.moduleClass
      )
    case _ => false
  }

  private def constructs(body: tpd.Tree, cls: Symbol)(using Context): Boolean = body.existsSubTree {
    case select: tpd.Select if select.name == nme.copy => select.symbol.owner == cls
    case tree                                          => construction(tree, cls)
  }

  // A case class a pattern match examines is not a wrapper whose field every use reads.
  private def witnessed(selector: tpd.Tree, cases: List[tpd.CaseDef])(using Context): Unit = {
    val named = mutable.Set.empty[Symbol]
    named += classOf(selector.tpe)
    cases.foreach(_.pat.foreachSubTree(tree => named += classOf(tree.tpe)))
    named.foreach(cls => if (wrapperShape(cls).isDefined) wrapperMatched += cls)
  }

  // The classes of the build a type names, which a call's type arguments or a given's type make part of a format.
  private def mentioned(tpe: Type)(using Context): Vector[Symbol] = {
    val found = mutable.LinkedHashSet.empty[Symbol]
    Mentioned(found).traverse(tpe)
    found.toVector
  }

  private class Mentioned(found: mutable.Set[Symbol])(using Context) extends TypeTraverser {
    def traverse(t: Type): Unit = {
      val cls = classOf(t)
      if (cls.exists && output(cls).isDefined && cls.is(Flags.CaseClass) && wrapperShape(cls).isDefined)
        found += cls
      traverseChildren(t)
    }
  }

  private val Generated = Set(
    "canEqual",
    "productPrefix",
    "productArity",
    "productElement",
    "productElementName",
    "productElementNames",
    "productIterator",
    "hashCode",
    "equals",
    "toString",
    "copy",
    "apply",
    "unapply",
    "unapplySeq",
    "tupled",
    "curried",
    "fromProduct"
  )

  // The compiler's own members of a case class and its companion, whose operations on the value as a whole say
  // nothing of its users.
  private def generated(method: Symbol)(using Context): Boolean = {
    val owner  = method.owner
    val holder = owner.is(Flags.CaseClass) ||
      (owner.is(Flags.ModuleClass) && owner.companionClass.is(Flags.CaseClass))
    method.isConstructor || method.isOneOf(Flags.ParamAccessor | Flags.Accessor) ||
    holder && (method.is(Flags.Synthetic) || Generated(method.name.toString) || Accessor.matches(method.name.toString))
  }

  // A case class with one field, nothing written beside it, and nothing but Product and Serializable above it.
  private def plain(cls: Symbol)(using Context): Boolean = {
    val parents = cls.asClass.parentSyms.filterNot(parent => parent == defn.AnyClass || parent == defn.ObjectClass)
    val allowed = parents.forall(parent =>
      parent.fullName.toString match {
        case "scala.Product" | "java.io.Serializable" | "scala.Equals" => true
        case _                                                         => false
      }
    )
    def authored(owner: Symbol): Boolean = owner.info.decls.exists(member =>
      !member.isOneOf(Flags.Synthetic | Flags.ParamAccessor) && !member.isConstructor &&
        !Generated(member.name.toString) && !Accessor.matches(member.name.toString) &&
        !member.name.toString.startsWith("Mirrored")
    )
    allowed && !cls.isAllOf(Flags.EnumCase) && !cls.owner.is(Flags.Enum) &&
    !cls.asClass.parentSyms.exists(_.is(Flags.Sealed)) &&
    !cls.asClass.baseClasses.exists(_.fullName.toString == "scala.AnyVal") &&
    !authored(cls) && !(cls.companionModule.exists && authored(cls.companionModule.moduleClass))
  }

  private def accessorIndex(select: tpd.Select): Int = select.name.toString.drop(1).toInt - 1

  private def isTuple(tpe: Type)(using Context): Boolean =
    try defn.isTupleNType(tpe.widenDealias)
    catch { case _: TypeError => false }

  private def tupleArity(tpe: Type)(using Context): Int =
    try tpe.widenDealias.tupleElementTypes.getOrElse(Nil).size
    catch { case _: TypeError => 0 }

  private val Accessor        = "_[0-9]+".r
  private val TupleName       = "scala\\.Tuple[0-9]+".r
  private val ForwardingRight = Set(">>", "*>", "productR")
  private val ForwardingLeft  = Set("<*", "productL")
  private val Transforming    = Set("map", "flatMap")
}
