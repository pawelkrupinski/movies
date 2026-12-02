package tools.concurrent

import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.AtomicReference

/**
 * A value read from somewhere slow (a store, a browser fetch) and kept until it goes stale: ONE caller
 * refreshes it at a time, with no lock held, and every other caller is answered from the last value
 * at once. Only a caller that has no value yet waits -- for the refresh already under way, never for a
 * lock -- since there is nothing to answer from.
 *
 * What a `synchronized { if (stale) refresh(); value }` block was: there, every caller queued behind one slow
 * read, the last value or not. A refresh that fails (answers `None`) keeps the last value, so a caller keeps
 * being served it and the next caller past the staleness tries again.
 */
final class ExpiringSnapshot[A] {
  private val held     = new AtomicReference[Option[A]](None)
  private val inFlight = new AtomicReference[CompletableFuture[Unit]](null)

  /** The value now, whatever its age. */
  def peek: Option[A] = held.get()

  /** Drop the value when `matches` it -- the next [[get]] then has none, and refreshes. */
  def clearIf(matches: A => Boolean): Unit = {
    held.updateAndGet(current => current.filterNot(matches))
    ()
  }

  /** The value, refreshed first by `refresh` when `isStale(value)` (a failed refresh answers `None`). Exactly one caller
   *  runs `refresh`; a rival is answered from the last value, or waits for that refresh when there is none yet. A
   *  refresh that throws propagates to its caller, rivals see no new value. */
  def get(isStale: Option[A] => Boolean)(refresh: => Option[A]): Option[A] = {
    val seen = held.get()
    if (!isStale(seen)) seen
    else {
      val mine = new CompletableFuture[Unit]
      if (inFlight.compareAndSet(null, mine)) {
        try refresh.foreach(fresh => held.set(Some(fresh)))
        finally { inFlight.set(null); mine.complete(()) }
        held.get()
      } else {
        val rival = inFlight.get()
        if (seen.isEmpty && rival != null) rival.join()
        else if (seen.isEmpty) return get(isStale)(refresh)
        held.get()
      }
    }
  }
}
