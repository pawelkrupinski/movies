package ratchets.quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.transversers.XtensionCollectionLikeUI

/** The cyclomatic decisions the `mixed` measure does NOT count (Paweł, 2026-12-17, "2B"; MixedMethods.counted). The
  * complexity measures count them as before: MethodMeasures records each with its own `what`, so the cyclomatic
  * complexity and the cognitive score are unchanged, and only `mixed` leaves them out.
  *
  * SEQUENCING: a `for ... yield` whose first generator is an EFFECT (a ZIO, an Either, an Option, a Future, a Try ...)
  * sequences it, a `flatMap`/`map` chain written another way: it decides nothing, so it is no loop. A `for ... yield`
  * over a COLLECTION is a loop (a body per element), and so is every `for ... do`: it desugars to `foreach`, a body per
  * element. A guard (`if`) in any `for` still counts.
  *
  * TWO ARMS: a `match` of exactly two arms, neither a last unguarded `case _` (which counts none already), counts as
  * one decision, like the `if`/`else` it is (`Some`/`None`, `Left`/`Right`, `true`/`false`); its second arm is the
  * else. So does a partial-function literal of the same two arms (`.flatMap { case true => a(); case false => b() }`,
  * the match written as a lambda; v0.41.1). Three arms or more count as before, and a guard counts on its own.
  *
  * HOW A COLLECTION IS TOLD FROM AN EFFECT: the measure reads source text, with no types, so the first generator's
  * right-hand side is a collection only when its text proves one -- a collection's companion (`List(..)`, `Seq.empty`,
  * `Vector.fill(n)(x)`, `Chunk(..)`), `Nil`, a range (`1 to n`, `0 until n by 2`), a call only a collection answers or
  * whose result is always one (`toList`, `indices`, `keys`, `zipWithIndex`, `sortBy`, `split` ...), a collection's
  * `map`/`filter`/`take`/`++` ..., an ascription to a collection type, or a NAME the definition declares a collection:
  * a parameter or val typed `List[..]`, `Seq[..]`, `Map[..]`, `Array[..]`, a vararg, or a val bound to one of those
  * shapes. WHAT IT CANNOT SEE: a field of the class, another file's val, an alias of a collection type, or a call
  * returning one (`repository.all()` returning a `List`): read as an effect, so such a loop counts no decision (a known
  * undercount: 25 of the 117 `for`s read as sequencing in the first codebase measured, read by hand on 2026-12-17, were all
  * effects).
  *
  * A `for ... do` is a loop, a body per element, unless its first generator is PROVEN an Option: then its body runs at
  * most once, as the `for ... yield` over an Option is sequencing, and it is no decision (`for { network <-
  * confirmedOn(event); hot <- hotWallets.hotWallet(network); if credits(event, hot) } credited(network, ..)`; the guard
  * still counts). The proof is the text's, as for a collection: `Some(..)`, `Option(..)`, `headOption`, `lastOption`,
  * `toOption`, a `map`/`filter`/`flatMap`/`orElse` of one, an ascription to `Option`, a name the definition declares
  * `Option[..]` (parameter or val), or a call to a def OF THE SAME FILE declared `Option[..]` (a plain call, `this.` or
  * a class or object of that file as receiver; every def of that name in the file must be one). A call into another
  * file is no proof: it may return a list.
  */
object MixedDecisions {

  /** A `for ... yield` sequencing an effect: no decision for `mixed`. */
  val SequencingFor: String = "sequencing for"

  /** The second arm of a two-arm `match` or partial function: its else, no decision for `mixed`. */
  val TwoArmCase: String = "second of two cases"

  /** A `for ... do` over an Option: its body runs at most once, no decision for `mixed`. */
  val OptionalFor: String = "for over an option"

  /** The first of a type-test partial function's two cases (`{ case _: T => true; case _ => false }`): an
    * `isInstanceOf` written long, deciding nothing but the value's type; no decision for `mixed`.
    */
  val TypeTestCase: String = "type test case"

  /** A `&&` or `||` inside a Quill `quote { ... }`: a clause of the WHERE the database evaluates, no decision of the
    * method for `mixed` or `repo-decisions` (Paweł, 2026-12-19, "2 fix"). So is a lambda that lifts a value
    * (`entries.filter(row => row.id == lift(id) && ..)` handed to a helper that quotes it: a lift is valid only in a
    * quote). The argument of a `lift(..)` is Scala again: its operators stay decisions. The `what` is `sql &&` /
    * `sql ||`, so bin/ratchet-explain names it.
    */
  val SqlPredicatePrefix: String = "sql "

  def isSqlPredicate(what: String): Boolean = what.startsWith(SqlPredicatePrefix)

  /** Whether a match's or partial function's cases are TWO ARMS: exactly two, the last no default (an unguarded `case _`). */
  def twoArms(cases: Seq[Case]): Boolean =
    cases match {
      case Seq(_, second) => !(second.pat.is[Pat.Wildcard] && second.cond.isEmpty)
      case _              => false
    }

  /** The collection types a generator can walk (their simple names; a qualified `collection.Seq` is `Seq`). */
  val CollectionTypes: Set[String] = Set(
    "List",
    "Seq",
    "IndexedSeq",
    "LinearSeq",
    "Vector",
    "Set",
    "SortedSet",
    "Map",
    "SortedMap",
    "Iterable",
    "IterableOnce",
    "Iterator",
    "Array",
    "ArraySeq",
    "Range",
    "NumericRange",
    "LazyList",
    "Chunk",
    "NonEmptyChunk",
    "ListMap",
    "TreeMap",
    "TreeSet",
    "HashMap",
    "HashSet",
    "Queue",
    "Buffer",
    "ArrayBuffer",
    "ListBuffer"
  )

  /** Calls whose result is a collection whatever they are called on (no effect type answers them). */
  private val CollectionResults: Set[String] = Set(
    "toList",
    "toSeq",
    "toVector",
    "toSet",
    "toMap",
    "toArray",
    "toIndexedSeq",
    "toIterable",
    "toBuffer",
    "indices",
    "keys",
    "values",
    "keySet",
    "keysIterator",
    "valuesIterator",
    "zipWithIndex",
    "grouped",
    "sliding",
    "iterator",
    "view",
    "split",
    "linesIterator",
    "sorted",
    "sortBy",
    "sortWith",
    "distinct",
    "distinctBy",
    "reverse",
    "combinations",
    "permutations",
    "transpose",
    "to",
    "until",
    "::",
    ":::",
    "+:",
    ":+"
  )

  /** Calls whose result is a collection when their receiver is one (an effect's `map` is an effect). */
  private val CollectionPreserving: Set[String] = Set(
    "filter",
    "filterNot",
    "withFilter",
    "map",
    "flatMap",
    "collect",
    "flatten",
    "take",
    "drop",
    "takeRight",
    "dropRight",
    "takeWhile",
    "dropWhile",
    "slice",
    "tail",
    "init",
    "zip",
    "++",
    "concat",
    "by"
  )

  /** How deep a name is followed through the vals it is bound to. */
  private val MaxDepth = 6

  /** What a source file declares that a `for ... do` generator can be proven an Option by: the names of its defs
    * declared `Option[..]` (all the defs of the name), and the names of its classes, objects and traits (the receivers
    * of such a call).
    */
  final case class Declared(optionDefs: Set[String], owners: Set[String])

  object Declared {
    val Nothing: Declared = Declared(Set.empty, Set.empty)

    def in(tree: Tree): Declared = {
      val returns = tree.collect {
        case d: Defn.Def => d.name.value -> d.decltpe
        case d: Decl.Def => d.name.value -> Some(d.decltpe)
      }
      val owners = tree.collect {
        case c: Defn.Class  => c.name.value
        case c: Defn.Object => c.name.value
        case c: Defn.Trait  => c.name.value
      }
      Declared(
        returns.groupMap(_._1)(_._2).collect { case (name, types) if types.forall(_.exists(optionType)) => name }.toSet,
        owners.toSet)
    }
  }

  private def optionType(t: Type): Boolean = t match {
    case n: Type.Name   => n.value == "Option"
    case s: Type.Select => s.name.value == "Option"
    case a: Type.Apply  => optionType(a.tpe)
    case _              => false
  }

  /** Calls whose result is an Option whatever they are called on. */
  private val OptionResults: Set[String] = Set("headOption", "lastOption", "toOption")

  /** Calls whose result is an Option when their receiver is one. */
  private val OptionPreserving: Set[String] = Set("map", "flatMap", "filter", "filterNot", "orElse", "collect")

  /** The reading of one definition's `for`s: the names it declares (its parameters, vals and vars, anywhere in it). */
  def in(definition: Tree, declared: Declared = Declared.Nothing): Reading = {
    val typed = Map.newBuilder[String, Type]
    val bound = Map.newBuilder[String, Term]
    def single(patterns: Seq[Pat]): Option[String] = patterns match {
      case Seq(p: Pat.Var) => Some(p.name.value)
      case _               => None
    }
    def visit(t: Tree): Unit = {
      t match {
        case p: Term.Param => p.decltpe.foreach(typed += p.name.value -> _)
        case v: Defn.Val   =>
          single(v.pats).foreach(name => v.decltpe.fold(bound += name -> v.rhs)(typed += name -> _))
        case v: Defn.Var =>
          single(v.pats).foreach(name => v.decltpe.fold(bound += name -> v.body)(typed += name -> _))
        case _ =>
      }
      t.children.foreach(visit)
    }
    visit(definition)
    new Reading(typed.result(), bound.result(), declared)
  }

  /** Whether a definition's `for ... yield` sequences an effect, by its declared names' types and right-hand sides. */
  final class Reading(typed: Map[String, Type], bound: Map[String, Term], declared: Declared) {

    /** Whether `f` sequences an effect: its first generator's right-hand side is no collection the text proves. */
    def sequences(f: Term.ForYield): Boolean = f.enumsBlock.enums.headOption match {
      case Some(g: Enumerator.Generator)     => !collection(g.rhs, 0)
      case Some(g: Enumerator.CaseGenerator) => !collection(g.rhs, 0)
      case _                                 => false
    }

    /** Whether a `for ... do` runs its body at most once: its first generator is proven an Option. */
    def single(f: Term.For): Boolean = f.enumsBlock.enums.headOption match {
      case Some(g: Enumerator.Generator)     => option(g.rhs, 0)
      case Some(g: Enumerator.CaseGenerator) => option(g.rhs, 0)
      case _                                 => false
    }

    private def option(t: Term, depth: Int): Boolean = depth <= MaxDepth && (t match {
      case n: Term.Name      => optionName(n, depth)
      case s: Term.Select    => optionSelect(s, depth)
      case a: Term.Apply     => optionCall(a.fun, depth)
      case a: Term.ApplyType => option(a.fun, depth + 1)
      case a: Term.Ascribe   => optionType(a.tpe)
      case b: Term.Block     => lastTerm(b).exists(option(_, depth + 1))
      case _                 => false
    })

    private def optionName(n: Term.Name, depth: Int): Boolean =
      typed.get(n.value).exists(optionType) || bound.get(n.value).exists(option(_, depth + 1))

    private def optionSelect(s: Term.Select, depth: Int): Boolean =
      OptionResults(s.name.value) || OptionPreserving(s.name.value) && option(s.qual, depth + 1)

    /** Whether a call of `fun` is an Option: `Some(..)`, `Option(..)`, a def of this file declared one, or a `fun`
      * that is one itself.
      */
    private def optionCall(fun: Term, depth: Int): Boolean = fun match {
      case n: Term.Name   => n.value == "Some" || n.value == "Option" || declared.optionDefs(n.value)
      case s: Term.Select => declared.optionDefs(s.name.value) && ownReceiver(s.qual) || option(s, depth + 1)
      case other          => option(other, depth + 1)
    }

    /** The last statement of a block, when it is a term. */
    private def lastTerm(b: Term.Block): Option[Term] = b.stats.lastOption.collect { case last: Term => last }

    /** A call's receiver that is this file's own class or object (or `this`). */
    private def ownReceiver(t: Term): Boolean = t match {
      case n: Term.Name => declared.owners(n.value)
      case _: Term.This => true
      case _            => false
    }

    private def collection(t: Term, depth: Int): Boolean = depth <= MaxDepth && (t match {
      case n: Term.Name        => collectionName(n, depth)
      case s: Term.Select      => collectionSelect(s, depth)
      case a: Term.Apply       => collectionOf(a.fun, depth)
      case a: Term.ApplyType   => collectionOf(a.fun, depth)
      case op: Term.ApplyInfix => collectionInfix(op, depth)
      case a: Term.Ascribe     => collectionType(a.tpe)
      case b: Term.Block       => lastTerm(b).exists(collection(_, depth + 1))
      case _                   => false
    })

    private def collectionSelect(s: Term.Select, depth: Int): Boolean =
      companion(s.qual) || CollectionResults(s.name.value) ||
        CollectionPreserving(s.name.value) && collection(s.qual, depth + 1)

    /** Whether applying `fun` (to arguments or types) builds a collection: it is a collection's companion, or one. */
    private def collectionOf(fun: Term, depth: Int): Boolean = companion(fun) || collection(fun, depth + 1)

    private def collectionName(n: Term.Name, depth: Int): Boolean =
      n.value == "Nil" || typed.get(n.value).exists(collectionType) ||
        bound.get(n.value).exists(collection(_, depth + 1))

    private def collectionInfix(op: Term.ApplyInfix, depth: Int): Boolean =
      CollectionResults(op.op.value) ||
        CollectionPreserving(op.op.value) &&
          (collection(op.lhs, depth + 1) || op.argClause.values.exists(collection(_, depth + 1)))

    /** A collection type's companion: `List`, `Seq`, `scala.collection.immutable.Vector`. */
    private def companion(t: Term): Boolean = t match {
      case n: Term.Name   => CollectionTypes(n.value)
      case s: Term.Select => CollectionTypes(s.name.value) && s.qual.is[Term.Ref]
      case _              => false
    }

    private def collectionType(t: Type): Boolean = t match {
      case n: Type.Name     => CollectionTypes(n.value)
      case s: Type.Select   => CollectionTypes(s.name.value)
      case a: Type.Apply    => collectionType(a.tpe)
      case b: Type.ByName   => collectionType(b.tpe)
      case _: Type.Repeated => true
      case _                => false
    }
  }
}
