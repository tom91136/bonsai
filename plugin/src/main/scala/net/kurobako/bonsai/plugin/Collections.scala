package net.kurobako.bonsai.plugin

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.StdNames.tpnme
import dotty.tools.dotc.core.Symbols.Symbol
import dotty.tools.dotc.core.Symbols.defn
import dotty.tools.dotc.core.Types.Type
import net.kurobako.bonsai.lifting.*
import scala.collection.mutable

private object Collections {
  val Checks: Set[Check] = Set(Check.ParallelArrays, Check.SlidingPair)
}

/** Reports parallel local arrays of the same size updated together at the same index, and `sliding(2)` calls consumed
  * with a two-element sequence pattern where `zip` with `drop(1)` gives typed adjacent pairs.
  */
private class Collections(checks: Checks)(using Context) {
  private case class Candidate(definition: tpd.ValDef, size: String)

  private val ArrayFactories = Set("fill", "tabulate")
  private val Consumers      =
    Set("foreach", "map", "flatMap", "collect", "filter", "filterNot", "exists", "forall", "count", "withFilter")

  def run(tree: tpd.Tree): Unit = Walker().traverse(tree)

  private class Walker extends tpd.TreeTraverser {
    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case definition: tpd.DefDef if definition.symbol.is(Flags.Synthetic) && !definition.symbol.isAnonymousFunction =>
        ()
      case block: tpd.Block =>
        checkParallel(block)
        traverseChildren(block)
      case application @ tpd.Apply(function, List(argument)) if Trees.real(application) =>
        checkSliding(application, function, argument)
        traverseChildren(application)
      case _ => traverseChildren(tree)
    }
  }

  private def checkParallel(block: tpd.Block): Unit = {
    val candidates = block.stats.collect {
      case definition: tpd.ValDef
          if definition.symbol.exists && !definition.symbol.owner.isClass && !definition.symbol.is(Flags.Mutable) &&
            !definition.symbol.is(Flags.Synthetic) && definition.symbol.info.widen.isRef(defn.ArrayClass) =>
        arraySize(definition.rhs).flatMap(exprKey).map(size => definition.symbol -> Candidate(definition, size))
    }.flatten
    if (candidates.sizeIs >= 2) {
      val tracked = candidates.map(_._1).toSet
      val tracker = ArrayTracker(tracked)
      tracker.traverseBlock(block)
      val grouped = mutable.LinkedHashMap.empty[(String, List[(Int, Int, String)]), tpd.ValDef]
      candidates.foreach { (symbol, candidate) =>
        val sites = tracker.updates.get(symbol).map(_.toList).getOrElse(Nil)
        if (!tracker.escaped(symbol) && sites.nonEmpty) {
          val signature = (candidate.size, sites.sorted)
          grouped.get(signature) match {
            case Some(earlier) =>
              checks(
                Check.ParallelArrays,
                s"${candidate.definition.name} and ${earlier.name} are parallel arrays of the same size updated " +
                  "together at the same index; combine them into one array of a case class or tuple",
                candidate.definition.srcPos
              )
            case None => grouped(signature) = candidate.definition
          }
        }
      }
    }
  }

  private def exprKey(tree: tpd.Tree): Option[String] = Calls.peelInlined(tree) match {
    case tpd.Literal(constant)                                     => Some(s"L:${constant.tag}:${constant.value}")
    case _: tpd.This                                               => Some("this")
    case id: tpd.Ident if id.symbol.exists                         => Some(s"I:${id.symbol.id}")
    case select @ tpd.Select(qualifier, _) if select.symbol.exists =>
      if (select.symbol.is(Flags.Module)) Some(s"M:${select.symbol.id}")
      else exprKey(qualifier).map(q => s"S:$q.${select.symbol.id}")
    case tpd.Apply(function, arguments) =>
      for {
        called <- exprKey(function)
        passed <- sequence(arguments.map(exprKey))
      } yield s"$called(${passed.mkString(",")})"
    case tpd.TypeApply(function, _) => exprKey(function)
    case tpd.Typed(expression, _)   => exprKey(expression)
    case tpd.Block(Nil, expression) => exprKey(expression)
    case _                          => None
  }

  private def sequence(parts: List[Option[String]]): Option[List[String]] =
    parts.foldRight(Option(List.empty[String]))((part, rest) =>
      for {
        p <- part
        r <- rest
      } yield p :: r
    )

  @annotation.tailrec
  private def peelImplicits(tree: tpd.Tree): tpd.Tree = tree match {
    case tpd.Apply(inner: tpd.Apply, _) if inner.tpe.widen.isImplicitMethod => peelImplicits(inner)
    case other                                                              => other
  }

  private def arraySize(tree: tpd.Tree): Option[tpd.Tree] = peelImplicits(Calls.peelInlined(tree)) match {
    case tpd.Apply(tpd.TypeApply(tpd.Select(tpd.New(_), nme.CONSTRUCTOR), _), List(size))              => Some(size)
    case tpd.Apply(tpd.Select(tpd.New(_), nme.CONSTRUCTOR), List(size))                                => Some(size)
    case tpd.Apply(tpd.Apply(function, List(size)), List(_)) if arrayFactory(function, ArrayFactories) => Some(size)
    case tpd.Apply(function, List(size)) if arrayFactory(function, Set("ofDim"))                       => Some(size)
    case _                                                                                             => None
  }

  private def arrayFactory(tree: tpd.Tree, names: Set[String]): Boolean =
    Calls.selected(tree).exists(select => names(select.name.toString) && select.qualifier.symbol == defn.ArrayModule)

  private class ArrayTracker(tracked: Set[Symbol]) extends tpd.TreeTraverser {
    val updates: mutable.Map[Symbol, mutable.ListBuffer[(Int, Int, String)]] = mutable.Map.empty
    val escaped: mutable.Set[Symbol]                                         = mutable.Set.empty
    private val blocks = java.util.IdentityHashMap[tpd.Block, Int]()

    private def blockId(block: tpd.Block): Int =
      Option(blocks.get(block)).getOrElse {
        val id = blocks.size
        blocks.put(block, id)
        id
      }

    def traverseBlock(block: tpd.Block)(using Context): Unit = {
      val id         = blockId(block)
      val statements = block.stats :+ block.expr
      statements.foldLeft(0) { (epoch, statement) =>
        statement match {
          case tpd.Apply(tpd.Select(target: tpd.Ident, name), List(index, value))
              if name == nme.update && tracked(target.symbol) =>
            exprKey(index) match {
              case Some(key) => updates.getOrElseUpdate(target.symbol, mutable.ListBuffer.empty) += ((id, epoch, key))
              case None      => escaped += target.symbol
            }
            traverse(index)
            traverse(value)
            epoch
          case definition: tpd.ValDef if tracked(definition.symbol) =>
            traverse(definition.rhs)
            epoch
          case _: tpd.Assign =>
            traverse(statement)
            epoch + 1
          case _ =>
            traverse(statement)
            epoch
        }
      }: Unit
    }

    override def traverse(tree: tpd.Tree)(using Context): Unit = tree match {
      case block: tpd.Block                                                 => traverseBlock(block)
      case definition: tpd.DefDef if !definition.symbol.isAnonymousFunction => ()
      case _: tpd.TypeDef                                                   => ()
      case tpd.Apply(tpd.Select(id: tpd.Ident, name), List(index)) if name == nme.apply && tracked(id.symbol) =>
        traverse(index)
      case tpd.Select(id: tpd.Ident, name) if name == nme.length && tracked(id.symbol) => ()
      case tpd.Apply(tpd.Select(id: tpd.Ident, name), List(index, value))
          if name == nme.update && tracked(id.symbol) =>
        escaped += id.symbol
        traverse(index)
        traverse(value)
      case id: tpd.Ident if tracked(id.symbol) => escaped += id.symbol
      case _                                   => traverseChildren(tree)
    }
  }

  private def checkSliding(application: tpd.Apply, function: tpd.Tree, argument: tpd.Tree): Unit =
    Calls.selected(function).filter(select =>
      Consumers(select.name.toString) && slidingTwo(select.qualifier) && matchesPair(argument)
    ).foreach(_ =>
      checks(
        Check.SlidingPair,
        "sliding(2) yields a one-element window on a singleton sequence and needs a sequence pattern; " +
          "zip the sequence with its .drop(1) for typed adjacent pairs",
        application.srcPos
      )
    )

  private def slidingTwo(tree: tpd.Tree): Boolean = {
    val target = Calls.peelInlined(tree) match {
      case tpd.Apply(fn, List(tpd.Literal(size))) if size.value == 2                                       => Some(fn)
      case tpd.Apply(fn, List(tpd.Literal(size), tpd.Literal(step))) if size.value == 2 && step.value == 1 => Some(fn)
      case _                                                                                               => None
    }
    target.exists(fn =>
      Calls.selected(fn).exists(select => select.name.toString == "sliding" && repeatable(select.qualifier.tpe))
    )
  }

  private def repeatable(tpe: Type): Boolean =
    Classes.derives(tpe.widen, "scala.collection.Seq", "scala.collection.ArrayOps")

  private def matchesPair(argument: tpd.Tree): Boolean =
    Calls.lambda(argument).exists(lambda =>
      lambda.termParamss.flatten match {
        case List(parameter) =>
          Calls.peel(lambda.rhs) match {
            case tpd.Match(selector, cases) =>
              Calls.peel(selector).symbol == parameter.symbol && cases.exists(c => twoElementSequence(c.pat))
            case _ => false
          }
        case _ => false
      }
    ) || partialFunctionMatch(argument)

  private def partialFunctionMatch(argument: tpd.Tree): Boolean = Calls.peelInlined(argument) match {
    case tpd.Block(List(definition: tpd.TypeDef), _) if definition.symbol.isAnonymousClass =>
      definition.rhs match {
        case template: tpd.Template =>
          template.body.exists {
            case method: tpd.DefDef if method.name.toString == "applyOrElse" =>
              Calls.peel(method.rhs) match {
                case tpd.Match(_, cases)               => cases.exists(c => twoElementSequence(c.pat))
                case tpd.Block(_, tpd.Match(_, cases)) => cases.exists(c => twoElementSequence(c.pat))
                case _                                 => false
              }
            case _ => false
          }
        case _ => false
      }
    case _ => false
  }

  @annotation.tailrec
  private def peelPattern(pattern: tpd.Tree): tpd.Tree = pattern match {
    case tpd.Bind(_, body)  => peelPattern(body)
    case tpd.Typed(body, _) => peelPattern(body)
    case other              => other
  }

  private def twoElementSequence(pattern: tpd.Tree): Boolean = peelPattern(pattern) match {
    case tpd.UnApply(fun, _, List(tpd.SeqLiteral(List(first, second), _))) =>
      !seqWildcard(first) && !seqWildcard(second) && sequenceExtractor(fun)
    case tpd.UnApply(fun, _, List(first, second)) if fun.symbol.name.toString == "unapplySeq" =>
      !seqWildcard(first) && !seqWildcard(second) && sequenceExtractor(fun)
    case tpd.UnApply(outer, _, List(_, rest)) if outer.symbol.owner.linkedClass == defn.ConsClass =>
      peelPattern(rest) match {
        case tpd.UnApply(inner, _, List(_, tail)) if inner.symbol.owner.linkedClass == defn.ConsClass =>
          peelPattern(tail).symbol.name.toString == "Nil"
        case _ => false
      }
    case _ => false
  }

  @annotation.tailrec
  private def seqWildcard(pattern: tpd.Tree): Boolean = pattern match {
    case tpd.Typed(_, tpd.Ident(name)) => name == tpnme.WILDCARD_STAR
    case tpd.Bind(_, body)             => seqWildcard(body)
    case _                             => false
  }

  private def sequenceExtractor(fun: tpd.Tree): Boolean =
    fun.symbol.name.toString == "unapplySeq" &&
      (fun.symbol.owner.fullName.toString.startsWith("scala.collection.") ||
        Classes.derives(fun.tpe.widen.finalResultType, "scala.collection.Seq"))
}
