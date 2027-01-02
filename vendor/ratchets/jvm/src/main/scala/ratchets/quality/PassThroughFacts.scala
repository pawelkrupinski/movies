package ratchets.quality

import java.nio.file.Path

import scala.collection.mutable
import scala.quoted.Quotes

import PassThroughs.{Facts, Method, Parameter, Passing, Shape, Use, Used}

/** What [[PassThroughs]] reads of one compilation unit: its methods, their term parameters, and each use of a parameter in
  * a body (handed to a method as an argument, or read). A `val` bound to a parameter is the parameter.
  */
private[quality] object PassThroughFacts {

  def of(using quotes: Quotes)(root: Path, unit: quotes.reflect.Tree): Facts =
    new UnitReader[quotes.type](quotes)(ListAppends.relative(root, unit.pos.sourceFile.path), unit.pos.sourceFile.path).read(unit)

  /** Reads one unit; used by one thread, its builders complete once `read` returns. */
  final private class UnitReader[Q <: Quotes](val quotes: Q)(path: String, sourcePath: String) {
    import quotes.reflect.*

    private val methods = Vector.newBuilder[Method]
    private val parameters = Vector.newBuilder[Parameter]
    private val uses = Vector.newBuilder[Used]
    private val held = mutable.HashMap.empty[Symbol, (String, Int)]

    def read(unit: Tree): Facts = {
      Walk.traverseTree(unit)(Symbol.spliceOwner)
      Facts(methods.result(), parameters.result(), uses.result())
    }

    /** A class reached by name from its package: its members' full names are theirs alone. An anonymous class, or a class
      * inside a method, is not: two of one scope share a name.
      */
    private def named(owner: Symbol): Boolean = owner.isPackageDef || (owner.isClassDef && !owner.isAnonymousClass && named(owner.owner))

    private def key(symbol: Symbol): String =
      if (!named(symbol.owner)) s"$sourcePath:${symbol.pos.map(_.start).getOrElse(-1)}:${symbol.name}"
      else {
        val signature = symbol.signature
        s"${symbol.owner.fullName}.${symbol.name}(${signature.paramSigs.mkString(",")})${signature.resultSig}"
      }

    private def line(tree: Tree): Int = tree.pos.startLine + 1

    private def use(parameter: (String, Int), what: Use): Unit = uses += Used(parameter._1, parameter._2, what)

    private def heldBy(tree: Tree): Option[(String, Int)] = bare(tree) match {
      case name: Ident => held.get(name.symbol)
      case _           => None
    }

    private def bare(tree: Tree): Tree = tree match {
      case NamedArg(_, value)       => bare(value)
      case Typed(value, _)          => bare(value)
      case Inlined(_, Nil, value)   => bare(value)
      case Block(Nil, value)        => bare(value)
      case other                    => other
    }

    private def shapeOf(method: DefDef): Shape = {
      val symbol = method.symbol
      if (symbol.isClassConstructor) Shape.Constructor
      else if (method.rhs.isEmpty) Shape.Abstract
      else if (symbol.allOverriddenSymbols.nonEmpty || symbol.flags.is(Flags.Override)) Shape.Override
      else Shape.Plain
    }

    private def declared(method: DefDef): Unit = {
      val symbol = method.symbol
      val methodKey = key(symbol)
      val (calls, branches) = method.rhs.fold((0, 0))(Counting.of)
      methods += Method(methodKey, path, line(method), s"${symbol.owner.name}.${symbol.name}", shapeOf(method), calls, branches)
      method.termParamss.flatMap(clause => clause.params.map(clause -> _)).zipWithIndex.foreach { case ((clause, parameter), index) =>
        val passing =
          if (clause.isGiven || clause.isImplicit || parameter.name.startsWith("evidence$")) Passing.Context else Passing.Explicit
        val written = parameter.tpt.tpe.widenByName
        parameters += Parameter(methodKey, index, parameter.name, written.show(using Printer.TypeReprShortCode), written.typeSymbol.fullName, passing)
        if (!symbol.isClassConstructor) held(parameter.symbol) = (methodKey, index)
      }
    }

    private def companionApply(symbol: Symbol): Boolean =
      symbol.name == "apply" && symbol.owner.flags.is(Flags.Module) && symbol.owner.companionClass.exists

    /** What a call does with an argument that is a parameter: a constructor, a library call with no symbol, or an
      * extension method's receiver reads it; any other call is handed it.
      */
    private def argumentUse(callee: Symbol, index: Int): Use =
      if (callee.isNoSymbol || callee.isClassConstructor || companionApply(callee)) Use.Read
      else if (callee.flags.is(Flags.ExtensionMethod) && index == 0) Use.Read
      else Use.Forward(key(callee), index)

    private def applied(call: Apply, owner: Symbol): Unit = {
      val (function, arguments) = TastyCalls.flattened(using quotes)(call)
      arguments.zipWithIndex.foreach { (argument, index) =>
        heldBy(argument) match {
          case Some(parameter) => use(parameter, argumentUse(function.symbol, index))
          case None            => Walk.traverseTree(argument)(owner)
        }
      }
      function match {
        case Select(receiver, _) if heldBy(receiver).isDefined => heldBy(receiver).foreach(use(_, Use.Read))
        case other                                             => Walk.traverseTree(other)(owner)
      }
    }

    private object Walk extends TreeTraverser {
      override def traverseTree(tree: Tree)(owner: Symbol): Unit = tree match {
        case method: DefDef if !method.name.startsWith("$anonfun") && !method.symbol.flags.is(Flags.Synthetic) =>
          declared(method)
          method.rhs.foreach(traverseTree(_)(method.symbol))
        case value: ValDef => bound(value, owner)
        case call: Apply   => applied(call, owner)
        case other         => readOrWalked(other, owner)
      }

      /** A `val` bound to a parameter is the parameter; any other `val` is walked. */
      private def bound(value: ValDef, owner: Symbol): Unit = value.rhs.flatMap(heldBy) match {
        case Some(parameter) => held(value.symbol) = parameter
        case None            => traverseTreeChildren(value)(owner)
      }

      /** A parameter named, or a member of it selected, is read; anything else is walked. */
      private def readOrWalked(tree: Tree, owner: Symbol): Unit = tree match {
        case name: Ident if held.contains(name.symbol)         => use(held(name.symbol), Use.Read)
        case Select(receiver, _) if heldBy(receiver).isDefined => heldBy(receiver).foreach(use(_, Use.Read))
        case _                                                 => traverseTreeChildren(tree)(owner)
      }
    }

    /** A body's size: its calls (a curried call once) and its branches (`if`, `match`, `try`). */
    final private case class Size(calls: Int, branches: Int)

    /** A thin wrapper's body is one call and no branch. */
    private object Counting extends TreeAccumulator[Size] {
      def of(body: Term): (Int, Int) = {
        val size = foldTree(Size(0, 0), body)(Symbol.spliceOwner)
        (size.calls, size.branches)
      }

      def foldTree(sofar: Size, tree: Tree)(owner: Symbol): Size = tree match {
        case call: Apply =>
          val (function, arguments) = TastyCalls.flattened(using quotes)(call)
          val called = sofar.copy(calls = sofar.calls + 1)
          val withReceiver = function match {
            case Select(receiver, _) => foldTree(called, receiver)(owner)
            case _                   => called
          }
          foldTrees(withReceiver, arguments)(owner)
        case _: If | _: Match | _: Try => foldOverTree(sofar.copy(branches = sofar.branches + 1), tree)(owner)
        case _                         => foldOverTree(sofar, tree)(owner)
      }
    }
  }
}
