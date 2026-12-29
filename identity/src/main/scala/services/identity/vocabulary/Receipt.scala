package services.identity.vocabulary

import scala.collection.immutable.{AbstractMap, HashMap}

/**
 * A verdict's receipt as it is KEPT: the same `Map[Dependency, Long]` it was made as, in its own order, held as two arrays --
 * the dependencies, and their digests as primitive longs -- and, past [[Receipt.ScanUpTo]] entries, an open-addressing table of
 * positions to find one by. A stage keeps a receipt per stored verdict for as long as it runs and reads it on every apply; a hash
 * map held a node per entry and a boxed `Long` per digest (UK worker, 2026-12-07: ~67 bytes an entry, 6 MB of the verdicts'
 * 14.4 MB), this holds ~20.
 *
 * Read-only: one change ([[updated]], [[removed]]) is a plain hash map's again, for the caller that builds a receipt up.
 */
final class Receipt private (dependencies: Array[Dependency], digests: Array[Long], table: Array[Int]) extends AbstractMap[Dependency, Long] {
  override def size: Int        = dependencies.length
  override def knownSize: Int   = dependencies.length
  override def isEmpty: Boolean = dependencies.isEmpty

  override def get(key: Dependency): Option[Long] = {
    val at = positionOf(key)
    if at < 0 then None else Some(digests(at))
  }
  override def contains(key: Dependency): Boolean = positionOf(key) >= 0

  override def iterator: Iterator[(Dependency, Long)] = Iterator.tabulate(dependencies.length)(i => dependencies(i) -> digests(i))
  override def keysIterator: Iterator[Dependency]     = dependencies.iterator
  override def valuesIterator: Iterator[Long]         = digests.iterator
  override def foreachEntry[U](f: (Dependency, Long) => U): Unit = {
    @scala.annotation.tailrec def each(i: Int): Unit = if i < dependencies.length then { f(dependencies(i), digests(i)): Unit; each(i + 1) }
    each(0)
  }

  /** This receipt with each dependency as `canonical` has it, its digests and table the same: receipts handed the same object
   *  for equal dependencies hold each once, not once a receipt reading it. */
  def sharing(canonical: Dependency => Dependency): Receipt = new Receipt(dependencies.map(canonical), digests, table)

  override def removed(key: Dependency): Map[Dependency, Long] = HashMap.from(this).removed(key)
  override def updated[V1 >: Long](key: Dependency, value: V1): Map[Dependency, V1] = HashMap.from[Dependency, V1](this).updated(key, value)

  /** Where `key` is among the arrays, -1 for none. */
  private def positionOf(key: Dependency): Int =
    if table.length == 0 then scanned(key)
    else {
      probe(key, Receipt.spread(key.hashCode) & (table.length - 1))
    }

  /** Where `key` is from table slot `slot` on, probing linearly: -1 at the first empty slot. */
  @scala.annotation.tailrec private def probe(key: Dependency, slot: Int): Int =
    if table(slot) == 0 then -1
    else {
      val at = table(slot) - 1
      if dependencies(at) == key then at else probe(key, (slot + 1) & (table.length - 1))
    }

  private def scanned(key: Dependency): Int = {
    @scala.annotation.tailrec def at(i: Int): Int = if i >= dependencies.length then -1 else if dependencies(i) == key then i else at(i + 1)
    at(0)
  }
}

object Receipt {
  /** A receipt this small is searched, past it indexed: a table would cost more than a few comparisons. */
  val ScanUpTo = 8

  val empty: Receipt = new Receipt(Array.empty, Array.emptyLongArray, Array.emptyIntArray)

  /** `reads` as a receipt, in the order it iterates (itself when it is one). */
  def of(reads: collection.Map[Dependency, Long]): Receipt = reads match {
    case held: Receipt => held
    case _ if reads.isEmpty => empty
    case _ =>
      val dependencies = new Array[Dependency](reads.size)
      val digests      = new Array[Long](reads.size)
      reads.iterator.zipWithIndex.foreach { case ((read, digest), i) => dependencies(i) = read; digests(i) = digest }
      new Receipt(dependencies, digests, tableOf(dependencies))
  }

  /** The positions of `dependencies` by hash, each as position + 1 (0 an empty slot), at most half full; none for a receipt to scan. */
  private def tableOf(dependencies: Array[Dependency]): Array[Int] =
    if dependencies.length <= ScanUpTo then Array.emptyIntArray
    else {
      val table = new Array[Int](Integer.highestOneBit(dependencies.length * 2 - 1) << 1)
      val mask  = table.length - 1
      dependencies.indices.foreach { at =>
        @scala.annotation.tailrec def free(slot: Int): Int = if table(slot) != 0 then free((slot + 1) & mask) else slot
        table(free(spread(dependencies(at).hashCode) & mask)) = at + 1
      }
      table
    }

  private[identity] def spread(hash: Int): Int = hash ^ (hash >>> 16)
}
