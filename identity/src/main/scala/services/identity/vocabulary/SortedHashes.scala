package services.identity.vocabulary

import scala.compiletime.asMatchable

/**
 * A set of hashes held as one sorted array, each once — what [[VenueNames]] and [[ProseWords]] keep of a text instead
 * of the text: a corpus holds one per listing and per film read. `S` is the set's own kind, which every operation
 * answers in and which [[equals]] compares within.
 */
abstract class SortedHashes[S <: SortedHashes[S]](private[identity] final val held: Array[Int]) { self: S =>
  /** A set of `S`'s kind holding `sorted` (sorted, each once, possibly empty). */
  protected def holding(sorted: Array[Int]): S
  /** What one hash stands for, as [[toString]] counts them ("words", "pairs"). */
  protected def unit: String

  def isEmpty: Boolean  = held.length == 0
  def nonEmpty: Boolean = !isEmpty
  /** How many hashes it holds. */
  def size: Int = held.length
  /** Its hashes, as a recorded fixture or a stored record keeps them (the companion's `ofHashes`). */
  def hashes: Seq[Int] = held.toSeq

  /** Does it hold every one of `hashes` (and at least one)? */
  protected final def holdsAll(hashes: Array[Int]): Boolean = holdsAll(hashes, 0, hashes.length)
  /** Does it hold every one of `hashes` from `from` until `until` (and at least one)? */
  protected final def holdsAll(hashes: Array[Int], from: Int, until: Int): Boolean = {
    until > from && holdsFrom(hashes, from, until)
  }
  @scala.annotation.tailrec private final def holdsFrom(hashes: Array[Int], i: Int, until: Int): Boolean = {
    i >= until || (java.util.Arrays.binarySearch(held, hashes(i)) >= 0 && holdsFrom(hashes, i + 1, until))
  }

  def ++(other: S): S =
    if other.isEmpty then this else if isEmpty then other else holding((held ++ other.held).distinct.sorted)
  /** The hashes it holds that `other` does not. */
  def --(other: S): S =
    if isEmpty || other.isEmpty then this else holding(held.filter(java.util.Arrays.binarySearch(other.held, _) < 0))
  /** The hashes both hold. */
  def &(other: S): S =
    if isEmpty then this else if other.isEmpty then other else holding(held.filter(java.util.Arrays.binarySearch(other.held, _) >= 0))

  override def equals(other: Any): Boolean = other.asMatchable match {
    case that: SortedHashes[?] => (that.getClass eq getClass) && java.util.Arrays.equals(held, that.held)
    case _                     => false
  }
  override def hashCode: Int = java.util.Arrays.hashCode(held)
  override def toString: String = {
    val kind = getClass.getSimpleName
    if isEmpty then s"$kind()" else f"$kind(${held.length} $unit #$hashCode%08x)"
  }
}

object SortedHashes {
  /** `hashes` sorted, each once, in an array of its own. */
  def of(hashes: Seq[Int]): Array[Int] = hashes.toArray.distinct.sorted

  /** The first `count` of `hashes`, sorted, each once, in an array of its own, `hashes` left as it was — no boxing: for
   *  a set read at intake off every listing. One copy, and a second only where a hash repeats. */
  def sortedDistinct(hashes: Array[Int], count: Int): Array[Int] =
    if count == 0 then Array.emptyIntArray
    else {
      val sorted = java.util.Arrays.copyOf(hashes, count)
      java.util.Arrays.sort(sorted)
      @scala.annotation.tailrec def compacted(i: Int, kept: Int): Int =
        if i >= count then kept
        else if sorted(i) != sorted(kept - 1) then { sorted(kept) = sorted(i); compacted(i + 1, kept + 1) }
        else compacted(i + 1, kept)
      val kept = compacted(1, 1)
      if kept == count then sorted else java.util.Arrays.copyOf(sorted, kept)
    }
}
