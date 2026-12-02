package tools.concurrent

import java.util.concurrent.locks.ReentrantLock

/** THE ONE LOCK HELPER (tools.Exclusive is gone; a single-key section is a [[StripedSerial]] or a [[SerialRunner]]).
 *  WHY A LOCK: its one caller (TmdbStore) reads and writes a BATCH of documents, several keys in one section; a single-writer
 *  queue per key cannot hold two keys at once, and the store offers no compare-and-set across documents. A fixed array keeps the
 *  locks bounded however many keys come.
 *
 *  A lock per key, striped over [[StripedLocks.Stripes]] locks: work on one key is serial, work on different keys
 *  proceeds side by side (bar a stripe they happen to share). Several keys are locked in one order,
 *  so two holders never deadlock. */
final class StripedLocks {
  import StripedLocks.Stripes
  private val locks = Array.fill(Stripes)(new ReentrantLock())

  /** `body` holding the locks of every key in `keys`. */
  def locking[A](keys: Iterable[String])(body: => A): A = {
    val held = keys.iterator.map(key => Math.floorMod(key.hashCode, Stripes)).toSeq.distinct.sorted.map(locks)
    held.foreach(_.lock())
    try body finally held.reverseIterator.foreach(_.unlock())
  }
}

object StripedLocks {
  /** Enough that the threads a take-up or a scrape walk runs on rarely meet on one stripe. */
  val Stripes = 1024
}
