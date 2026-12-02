package tools

/** A stored value with the version of the document it was read from: the count of writes the document has taken.
 *  Version 0 is a document nothing has written under a version yet -- absent, or stored before versions were kept --
 *  so a store needs no migration: its first conditional write expects 0 and leaves 1. */
final case class Versioned[+A](value: A, version: Long)

/** The answer of a write the store executes only while the document is still at the version the decision read
 *  (a Mongo `updateOne` filtered on it; the in-memory store's compare-and-set). */
enum VersionedWrite {
  /** The write landed over the version it expected; the document is one version on. */
  case Landed
  /** The document had moved on: nothing was written, and the decision is made again over what is there now. */
  case Moved
  /** The store could not write (logged by it, never thrown into a scrape): the document is as it was. */
  case Failed
}

object VersionedWrite {
  /** From a store's answer: whether the guard matched, `None` when the write failed. */
  def of(matched: Option[Boolean]): VersionedWrite = matched match {
    case Some(true)  => Landed
    case Some(false) => Moved
    case None        => Failed
  }
}
