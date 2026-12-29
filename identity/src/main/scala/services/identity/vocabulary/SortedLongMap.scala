package services.identity.vocabulary

import scala.collection.immutable.LongMap

/**
 * An immutable map from Long keys, as two arrays sorted by key: 12 bytes an entry and no hash node, table or boxed key —
 * for a map read many times and replaced in one step ([[merged]]). An open-addressing map kept at half load was ~30 bytes
 * an entry (the venue slot memo's ~200k on worker-us).
 *
 * The arrays are shared from one merge to the next, the changes since they were built held beside them (`overlay`, a
 * removed key as null) until they reach [[SortedLongMap.compactAt]] of them: the venue slot memo merges, every light
 * projection, the tens of thousands of entries it looked up — almost all the very ones it holds — and a few it built.
 * Copied whole each time, the arrays lived until the next projection: minutes, so promoted to the old generation every
 * projection, to die there.
 */
private[identity] final class SortedLongMap[V <: AnyRef] private (keys: Array[Long], values: Array[AnyRef],
                                                                   overlay: LongMap[AnyRef | Null], val size: Int) {
  private def inBase(key: Long): Int = java.util.Arrays.binarySearch(keys, key)

  def get(key: Long): Option[V] = Option(lookup(key).asInstanceOf[V])

  /** The value held under `key`, null for none. */
  private def lookup(key: Long): AnyRef | Null = overlay.get(key) match {
    case Some(v) => v
    case None    => val i = inBase(key); if i >= 0 then values(i) else null
  }

  /** Whether the overlay names `key` — LongMap's own `get`, which neither boxes the key nor allocates for one it lacks. */
  private def overlaid(key: Long): Boolean = overlay.nonEmpty && overlay.get(key).isDefined

  def valuesIterator: Iterator[V] =
    (keys.indices.iterator.filterNot(i => overlaid(keys(i))).map(values(_)) ++ overlay.valuesIterator.filter(_ ne null))
      .map(_.asInstanceOf[V])

  /** This map without the keys `removed` holds, and with `added` over it (an added key is kept whether or not removed). A
   *  key added with the value held — the same object, or an equal one — is no change; a merge of none is this map. */
  def merged(added: scala.collection.Map[Long, V], removed: Long => Boolean = _ => false): SortedLongMap[V] =
    if size == 0 && overlay.isEmpty then SortedLongMap.of(added) else mergedOver(added, removed)

  private def mergedOver(added: scala.collection.Map[Long, V], removed: Long => Boolean): SortedLongMap[V] = {
    val change = new SortedLongMap.PendingMerge(overlay, size)
    added.foreachEntry { (k, v) =>
      val held = lookup(k)
      if held eq null then { if v ne null then change.add(k, v) } else if !java.util.Objects.equals(held, v) then change.replace(k, v)
    }
    removeHeld(change, k => removed(k) && !added.contains(k))
    rebuilt(change.overlay, change.size)
  }

  /** Every key this map holds that is `gone`, removed in `change`. */
  private def removeHeld(change: SortedLongMap.PendingMerge, gone: Long => Boolean): Unit = {
    var i = 0
    while i < keys.length do { val k = keys(i); if !overlaid(k) && gone(k) then change.hide(k); i += 1 }   // no boxing of 200k keys
    overlay.foreach { case (k, v) => if (v ne null) && gone(k) then removeOverlaid(change, k) }
  }
  private def removeOverlaid(change: SortedLongMap.PendingMerge, key: Long): Unit =
    if inBase(key) >= 0 then change.hide(key) else change.drop(key)

  /** This map's arrays with `next` beside them: this map itself when nothing changed, the arrays built again once `next`
   *  holds [[SortedLongMap.compactAt]] changes. */
  private def rebuilt(next: LongMap[AnyRef | Null], count: Int): SortedLongMap[V] =
    if next eq overlay then this
    else if next.size >= SortedLongMap.compactAt(keys.length) then SortedLongMap.compact(keys, values, next, count)
    else new SortedLongMap[V](keys, values, next, count)
}

private[identity] object SortedLongMap {
  /** A merge's changes as it makes them: the overlay it builds (a removed key of the arrays as null) and the entries the
   *  map will hold. */
  private final class PendingMerge(var overlay: LongMap[AnyRef | Null], var size: Int) {
    /** `value` under a key held already. */
    def replace(key: Long, value: AnyRef | Null): Unit = overlay = overlay.updated(key, value)
    /** `value` under a key not held. */
    def add(key: Long, value: AnyRef): Unit = { replace(key, value); size += 1 }
    /** A key of the arrays removed: hidden behind a null until they are built again. */
    def hide(key: Long): Unit = { replace(key, null); size -= 1 }
    /** A key the overlay alone holds, removed. */
    def drop(key: Long): Unit = { overlay = overlay - key; size -= 1 }
  }

  def empty[V <: AnyRef]: SortedLongMap[V] = new SortedLongMap[V](Array.emptyLongArray, Array.emptyObjectArray, LongMap.empty, 0)

  /** `entries` as arrays, built straight from them: what [[SortedLongMap.merged]] of an empty map is. Folded through the
   *  overlay instead, a whole-corpus projection's memo (~100k entries on worker-us, twice) built an immutable `LongMap` an
   *  entry at a time — ~100 MB of path copies at every boot's first projection, beside the boot's other work — only to
   *  copy it into these arrays. A null value is no entry, as in a merge. */
  private[identity] def of[V <: AnyRef](entries: scala.collection.Map[Long, V]): SortedLongMap[V] = {
    val keys = new Array[Long](entries.size)
    var n    = 0
    entries.foreachEntry((k, v) => if v != null then { keys(n) = k; n += 1 })
    if n == 0 then empty
    else {
      val sorted = if n == keys.length then keys else java.util.Arrays.copyOf(keys, n)
      java.util.Arrays.sort(sorted)
      val values = new Array[AnyRef](n)
      var i = 0
      while i < n do { values(i) = entries(sorted(i)); i += 1 }
      new SortedLongMap[V](sorted, values, LongMap.empty, n)
    }
  }

  /** How many changes a map of `base` entries holds beside its arrays before it builds them again: an 8th of them, so its
   *  arrays are built again once every ~30 light projections on worker-us, not every one. */
  private[identity] def compactAt(base: Int): Int = math.max(1024, base / 8)

  /** The arrays built again from the base's and the overlay's entries, merged by key: a base entry the overlay names
   *  (replaced, or removed as null) gives way to the overlay's. */
  private def compact[V <: AnyRef](keys: Array[Long], values: Array[AnyRef], overlay: LongMap[AnyRef | Null], size: Int): SortedLongMap[V] = {
    val outK = new Array[Long](size)
    val outV = new Array[AnyRef](size)
    val adds = overlay.iterator.filter(_._2 ne null).toArray.sortInPlaceBy(_._1)
    var i, j, n = 0
    def emit(k: Long, v: AnyRef): Unit = { outK(n) = k; outV(n) = v; n += 1 }
    while i < keys.length || j < adds.length do {
      if baseFirst(keys, i, adds, j) then { if overlay.get(keys(i)).isEmpty then emit(keys(i), values(i)); i += 1 }
      else { emit(adds(j)._1, adds(j)._2.nn); j += 1 }   // .nn: `adds` kept only the overlay's non-null values
    }
    new SortedLongMap[V](outK, outV, LongMap.empty, size)
  }

  /** Does the merge read the base's `i`th key before the overlay's `j`th add: none left of the adds, or a key no greater
   *  (an equal one the overlay names, so it is dropped before its add is read)? */
  private def baseFirst(keys: Array[Long], i: Int, adds: scala.collection.mutable.ArraySeq[(Long, AnyRef | Null)], j: Int): Boolean =
    j >= adds.length || (i < keys.length && keys(i) <= adds(j)._1)
}
