package tools

/** A stored value with the version of the document it was read from: the count of writes the document has taken.
 *  Version 0 is a document nothing has written under a version yet -- absent, or stored before versions were kept --
 *  so a store needs no migration: its first conditional write expects 0 and leaves 1. */
final case class Versioned[+A](value: A, version: Long)

object Versioned {
  /** An in-memory store's compare-and-set over its keyed rows: `key`'s row replaced by `value`, one version on, only while
   *  it is still at `expected` (a row never written is at 0); else `rows` unchanged and [[VersionedWrite.Moved]]. */
  def putIf[K, A](rows: Map[K, Versioned[A]], key: K, expected: Long)(value: => A): (Map[K, Versioned[A]], VersionedWrite) =
    if rows.get(key).fold(0L)(_.version) != expected then (rows, VersionedWrite.Moved)
    else (rows.updated(key, Versioned(value, expected + 1)), VersionedWrite.Landed)
}

/** The answer of a write the store executes only while the document is still at the version the decision read
 *  (a Mongo `updateOne` filtered on it; the in-memory store's compare-and-set). */
enum VersionedWrite derives CanEqual {
  /** The write landed over the version it expected; the document is one version on. */
  case Landed
  /** The document had moved on: nothing was written, and the decision is made again over what is there now. */
  case Moved
  /** The store could not write (logged by it, never thrown into a scrape): the document is as it was. */
  case Failed
}

object VersionedWrite {
  /** From a store's answer: whether the guard matched. */
  def of(matched: Boolean): VersionedWrite = if matched then Landed else Moved
}
