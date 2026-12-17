package quality

import scala.meta.*

/** The cyclomatic decisions the `mixed` measure does NOT count (the owner, 2026-12-17, "2B"; MixedMethods.counted). The
 *  complexity measures count them as before: MethodMeasures records each with its own `what`, so the cyclomatic
 *  complexity and the cognitive score are unchanged, and only `mixed` leaves them out.
 *
 *  SEQUENCING: a `for ... yield` whose first generator is an EFFECT (a ZIO, an Either, an Option, a Future, a Try ...)
 *  sequences it, a `flatMap`/`map` chain written another way: it decides nothing, so it is no loop. A `for ... yield`
 *  over a COLLECTION is a loop (a body per element), and so is every `for ... do`: it desugars to `foreach`, a body per
 *  element. A guard (`if`) in any `for` still counts.
 *
 *  TWO ARMS: a `match` of exactly two arms, neither a last unguarded `case _` (which counts none already), counts as one
 *  decision, like the `if`/`else` it is (`Some`/`None`, `Left`/`Right`, `true`/`false`); its second arm is the else.
 *  Three arms or more count as before.
 *
 *  HOW A COLLECTION IS TOLD FROM AN EFFECT: the measure reads source text, with no types, so the first generator's
 *  right-hand side is a collection only when its text proves one -- a collection's companion (`List(..)`,
 *  `Seq.empty`, `Vector.fill(n)(x)`, `Chunk(..)`), `Nil`, a range (`1 to n`, `0 until n by 2`), a call only a
 *  collection answers or whose result is always one (`toList`, `indices`, `keys`, `zipWithIndex`, `sortBy`, `split`
 *  ...), a collection's `map`/`filter`/`take`/`++` ..., an ascription to a collection type, or a NAME the definition
 *  declares a collection: a parameter or val typed `List[..]`, `Seq[..]`, `Map[..]`, `Array[..]`, a vararg, or a val
 *  bound to one of those shapes. WHAT IT CANNOT SEE: a field of the class, another file's val, an alias of a
 *  collection type, or a call returning one (`repository.all()` returning a `List`): read as an effect, so such a loop
 *  counts no decision (a known undercount: the one `for` read as sequencing in the mixed methods on 2026-12-17 is a
 *  `Try`'s). A `for ... do` over an Option is a loop here too: its `foreach` is the body.
 */
object MixedDecisions {

  /** A `for ... yield` sequencing an effect: no decision for `mixed`. */
  val SequencingFor = "sequencing for"

  /** The second arm of a two-arm `match`: its else, no decision for `mixed`. */
  val TwoArmCase = "second of two cases"

  /** Whether a match's cases are TWO ARMS: exactly two, the last no default (an unguarded `case _`). */
  def twoArms(cases: Seq[Case]): Boolean =
    cases.size == 2 && !(cases.last.pat.isInstanceOf[Pat.Wildcard] && cases.last.cond.isEmpty)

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

  /** The reading of one definition's `for`s: the names it declares (its parameters, vals and vars, anywhere in it). */
  def in(definition: Tree): Reading = {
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
    new Reading(typed.result(), bound.result())
  }

  /** Whether a definition's `for ... yield` sequences an effect, by its declared names' types and right-hand sides. */
  final class Reading(typed: Map[String, Type], bound: Map[String, Term]) {

    /** Whether `f` sequences an effect: its first generator's right-hand side is no collection the text proves. */
    def sequences(f: Term.ForYield): Boolean = f.enumsBlock.enums.headOption match {
      case Some(g: Enumerator.Generator)     => !collection(g.rhs, 0)
      case Some(g: Enumerator.CaseGenerator) => !collection(g.rhs, 0)
      case _                                 => false
    }

    private def collection(t: Term, depth: Int): Boolean = depth <= MaxDepth && (t match {
      case n: Term.Name =>
        n.value == "Nil" || typed.get(n.value).exists(collectionType) || bound
          .get(n.value)
          .exists(collection(_, depth + 1))
      case s: Term.Select =>
        companion(s.qual) || CollectionResults(s.name.value) ||
        CollectionPreserving(s.name.value) && collection(s.qual, depth + 1)
      case a: Term.Apply     => companion(a.fun) || collection(a.fun, depth + 1)
      case a: Term.ApplyType => companion(a.fun) || collection(a.fun, depth + 1)
      case op: Term.ApplyInfix =>
        CollectionResults(op.op.value) ||
        CollectionPreserving(op.op.value) && (collection(op.lhs, depth + 1) || op.argClause.values.exists(
          collection(_, depth + 1)))
      case a: Term.Ascribe => collectionType(a.tpe)
      case b: Term.Block   =>
        b.stats.lastOption.exists {
          case last: Term => collection(last, depth + 1)
          case _          => false
        }
      case _ => false
    })

    /** A collection type's companion: `List`, `Seq`, `scala.collection.immutable.Vector`. */
    private def companion(t: Term): Boolean = t match {
      case n: Term.Name   => CollectionTypes(n.value)
      case s: Term.Select => CollectionTypes(s.name.value) && s.qual.isInstanceOf[Term.Ref]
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
