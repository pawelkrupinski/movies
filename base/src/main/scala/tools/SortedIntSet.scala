package tools

import scala.collection.immutable.{AbstractSet, ArraySeq}

/**
 * A set of ints held UNBOXED: its members ascending in one `int[]`. A `Set[Int]` of ids above the JVM's small-integer
 * cache (a TMDB id) holds a 16-byte `Integer` per member beside its own trie nodes; this holds 4 bytes a member.
 * Built once and read many times: `contains` is a binary search, `incl` and `excl` copy the array. Equal to, and hashing
 * as, any `Set[Int]` of the same members; it iterates them ascending.
 */
final class SortedIntSet private (members: Array[Int]) extends AbstractSet[Int] {
  def contains(elem: Int): Boolean = java.util.Arrays.binarySearch(members, elem) >= 0
  def iterator: Iterator[Int]      = members.iterator
  override def size: Int           = members.length
  override def knownSize: Int      = members.length
  def incl(elem: Int): SortedIntSet = if (contains(elem)) this else SortedIntSet.from(members :+ elem)
  def excl(elem: Int): SortedIntSet = if (contains(elem)) new SortedIntSet(members.filter(_ != elem)) else this
  /** Its members ascending, on its own array. */
  def ascending: Seq[Int] = new ArraySeq.ofInt(members)
}

object SortedIntSet {
  def from(ints: IterableOnce[Int]): SortedIntSet = {
    val sorted = ints.iterator.toArray
    java.util.Arrays.sort(sorted)
    var kept = 0
    sorted.indices.foreach { i => if (i == 0 || sorted(i) != sorted(i - 1)) { sorted(kept) = sorted(i); kept += 1 } }
    new SortedIntSet(if (kept == sorted.length) sorted else java.util.Arrays.copyOf(sorted, kept))
  }
}
