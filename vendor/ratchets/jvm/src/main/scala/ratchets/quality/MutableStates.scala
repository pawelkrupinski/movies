package ratchets.quality

import java.nio.file.Path

import scala.quoted.Quotes

import ListAppends.{Hit, Result}

/** THE `object-state` AND `mutable-signature` KINDS (opt-in: the measure rules' `opt-in<TAB>object-state` and
  * `opt-in<TAB>mutable-signature` rows), read from the compiled code over production sources; one hit a field or a
  * parameter, one row a source.
  *
  *   - `object-state`: a singleton object's mutable state, shared by the whole JVM: a `var` in the body of an object (at
  *     the top level or inside another object), or a `val` / `lazy val` holding a mutable value (a mutable collection, a
  *     java.util collection or map, an atomic, an array, a string builder, a thread-local, a cache) that other code can
  *     reach or that the object writes to after building it, and any cache. A constant, a `val` of an immutable value and a private
  *     lookup table only read are not counted, nor a class's fields (each instance's own), nor a method's locals.
  *   - `mutable-signature`: a method or a constructor whose parameter or result is a mutable collection
  *     (`scala.collection.mutable`, a builder, a java.util collection or map). An override's signature is its
  *     interface's, counted there; a synthetic method is the compiler's. A parameter the `mutable-sink` kind counts, when
  *     that kind is on, is left to it, and a type a `mutable-allowed` row names (a library demands it) is not counted.
  */
object MutableStates {

  val ObjectStateKind: String = "object-state"
  val SignatureKind: String = "mutable-signature"

  /** What each kind finds in one unit, before the production sources are known. */
  final private[quality] case class Found(objectState: Vector[Hit], signatures: Vector[Signed]) {
    def ++(more: Found): Found = Found(objectState ++ more.objectState, signatures ++ more.signatures)
  }

  private[quality] object Found {
    val Empty: Found = Found(Vector.empty, Vector.empty)
  }

  /** A mutable-signature hit and the last name of the mutable type it names (what `mutable-allowed` rows match). */
  final private[quality] case class Signed(hit: Hit, typeName: String)

  /** What makes a type a mutable collection: a base class in a package, or one of these. */
  private val Collections = Kinds(Seq("scala.collection.mutable."), Set("java.util.Collection", "java.util.Map"))

  /** What makes a type a holder of mutable state an object may not keep: a collection, or one of these. */
  private val Holders = Kinds(
    Collections.packages :+ "java.util.concurrent.atomic.",
    Collections.names ++ Set(
      "scala.Array", "java.lang.AbstractStringBuilder", "java.lang.ThreadLocal", "scala.util.DynamicVariable",
      "com.github.benmanes.caffeine.cache.Cache", "com.github.benmanes.caffeine.cache.AsyncCache"))

  /** A cache is written by its reads (a `get` computes and keeps what is missing): held in an object it is state, always. */
  private val Caches = Kinds(Nil, Set("com.github.benmanes.caffeine.cache.Cache", "com.github.benmanes.caffeine.cache.AsyncCache"))

  final private case class Kinds(packages: Seq[String], names: Set[String]) {
    def holds(base: String): Boolean = names(base) || packages.exists(base.startsWith)
  }

  /** The signatures less those of an `allowed` type, and less the parameters `sinks` counts (by source, line and name). */
  private[quality] def signatures(found: Seq[Signed], tastyFiles: Int, allowed: Set[String], sinks: Option[Result]): Result = {
    val counted = sinks.toSeq.flatMap(_.hits).map(hit => (hit.path, hit.line, nameOf(hit))).toSet
    val kept = found.filterNot(signed => allowed(signed.typeName)).map(_.hit)
    Result(kept.filterNot(hit => counted((hit.path, hit.line, nameOf(hit)))).distinct.sortBy(hit => (hit.path, hit.line, hit.call)), tastyFiles)
  }

  private def nameOf(hit: Hit): String = hit.call.takeWhile(_ != ':')

  /** The hits one compilation unit holds; [[TastyRules]] reads it beside the other rules in one pass. */
  private[quality] def found(using quotes: Quotes)(root: Path, unit: quotes.reflect.Tree): Found = {
    import quotes.reflect.*
    val path = ListAppends.relative(root, unit.pos.sourceFile.path)
    val state = Vector.newBuilder[Hit]
    val signatures = Vector.newBuilder[Signed]
    val walk = new TreeTraverser {
      override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
        tree match {
          case singleton: ClassDef if global(singleton.symbol) => state ++= stateOf(path, singleton)
          case method: DefDef                                  => signatures ++= signatureOf(path, method)
          case _                                               => ()
        }
        super.traverseTree(tree)(owner)
      }
    }
    walk.traverseTree(unit)(Symbol.spliceOwner)
    Found(state.result(), signatures.result())
  }

  /** An object at the top level or inside other objects only: one instance for the JVM. */
  private def global(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean = {
    import quotes.reflect.*
    symbol.flags.is(Flags.Module) && (symbol.owner.isPackageDef || (symbol.owner.isClassDef && global(symbol.owner)))
  }

  private def stateOf(using quotes: Quotes)(path: String, singleton: quotes.reflect.ClassDef): Seq[Hit] = {
    import quotes.reflect.*
    def state(field: ValDef): Option[String] = {
      val flags = field.symbol.flags
      if (flags.is(Flags.Synthetic) || flags.is(Flags.Module)) None
      else if (flags.is(Flags.Mutable)) Some("a var")
      else
        Option.when(
          isMutable(field.tpt.tpe, Caches) ||
            (isMutable(field.tpt.tpe, Holders) && (!flags.is(Flags.Private) || written(field.symbol, singleton.body.filterNot(_ eq field)))))(
          "a mutable value")
    }
    singleton.body.collect { case field: ValDef => field -> state(field) }.collect { case (field, Some(what)) =>
      Hit(path, field.pos.startLine + 1, s"${field.name}: ${shown(field.tpt.tpe)}: $what the whole JVM shares; " +
        "hold it in an instance its owner creates, or make it immutable")
    }
  }

  /** The members that write to a mutable holder, by the names the Scala and Java collections, atomics and caches share. */
  private val Writers = Set(
    "put", "putAll", "putIfAbsent", "remove", "clear", "add", "addAll", "removeAll", "retainAll", "set", "lazySet", "compareAndSet",
    "getAndSet", "getAndIncrement", "getAndDecrement", "incrementAndGet", "decrementAndGet", "getAndAdd", "addAndGet",
    "updateAndGet", "getAndUpdate", "accumulateAndGet", "getAndAccumulate", "update", "+=", "++=", "-=", "--=", "addOne",
    "subtractOne", "append", "appendAll", "prepend", "prependAll", "insert", "insertAll", "offer", "poll", "push", "pop", "enqueue",
    "dequeue", "computeIfAbsent", "computeIfPresent", "compute", "merge", "replace", "replaceAll", "invalidate", "invalidateAll",
    "refresh", "getOrElseUpdate", "load", "setProperty", "drainTo", "take", "filterInPlace", "mapValuesInPlace", "sortInPlace")

  /** Whether `statements` write to `field` (call a writer on it) or hand it to other code, which may. */
  private def written(using quotes: Quotes)(field: quotes.reflect.Symbol, statements: List[quotes.reflect.Tree]): Boolean = {
    import quotes.reflect.*
    given CanEqual[Symbol, Symbol] = CanEqual.derived
    def isIt(tree: Tree): Boolean = tree match {
      case name: Ident    => name.symbol == field
      case Typed(term, _) => isIt(term)
      case _              => false
    }
    object Writes extends TreeAccumulator[Boolean] {
      def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean = found || (tree match {
        case call: Apply =>
          val (function, arguments) = TastyCalls.flattened(call)
          val writes = function match {
            case Select(receiver, name) => isIt(receiver) && Writers(name)
            case _                      => false
          }
          writes || arguments.exists(isIt) || foldOverTree(false, tree)(owner)
        case other => foldOverTree(false, other)(owner)
      })
    }
    Writes.foldTrees(false, statements)(field.owner)
  }

  private def signatureOf(using quotes: Quotes)(path: String, method: quotes.reflect.DefDef): Seq[Signed] = {
    import quotes.reflect.*
    val symbol = method.symbol
    // a default argument's getter (`name$default$N`) is the compiler's, its parameter already counted
    val skipped = symbol.flags.is(Flags.Synthetic) || method.name.startsWith("$anonfun") || method.name.contains("$default$") ||
      symbol.allOverriddenSymbols.nonEmpty || symbol.flags.is(Flags.Override)
    val parameters = for {
      parameter <- method.termParamss.flatMap(_.params)
      if isMutable(parameter.tpt.tpe, Collections)
    } yield Signed(Hit(path, parameter.pos.startLine + 1, s"${parameter.name}: ${shown(parameter.tpt.tpe)}: $Remedy"), nameOf(parameter.tpt.tpe))
    val result = Option.when(!symbol.isClassConstructor && isMutable(method.returnTpt.tpe, Collections))(
      Signed(Hit(path, method.pos.startLine + 1, s"${method.name} answers ${shown(method.returnTpt.tpe)}: $Remedy"), nameOf(method.returnTpt.tpe)))
    if (skipped) Nil else parameters ++ result
  }

  private val Remedy = "take and answer an immutable collection; keep the mutable one inside the method"

  private def isMutable(using quotes: Quotes)(written: quotes.reflect.TypeRepr, kinds: Kinds): Boolean = {
    val meant = written.widenByName.dealias
    meant.classSymbol.toSeq.flatMap(_ => meant.baseClasses.map(_.fullName)).exists(kinds.holds)
  }

  /** A type's last name, behind aliases: what a `mutable-allowed` row names. */
  private def nameOf(using quotes: Quotes)(written: quotes.reflect.TypeRepr): String = written.widenByName.dealias.typeSymbol.name

  private def shown(using quotes: Quotes)(written: quotes.reflect.TypeRepr): String =
    written.show(using quotes.reflect.Printer.TypeReprShortCode)

}
