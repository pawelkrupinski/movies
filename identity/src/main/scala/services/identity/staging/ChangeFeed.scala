package services.identity.staging

/**
 * What the identity system tells the staging screen as it happens, held until its publisher drains it: a bounded
 * first-in-first-out buffer between the threads that change takes (the projection) and the one that writes them out
 * (`services.identitystaging.IdentityStagingPublisher`). Full, it lets the oldest go and counts them: a publisher that stopped draining
 * never holds the worker's memory, and the next drain says how many it missed.
 */
final class ChangeFeed[A](capacity: Int) {
  require(capacity > 0, "a feed holds at least one change")
  // A concurrent deque with its size kept beside it (the deque's own `size` walks it): offers and the drain never wait
  // on one another. Under a race the cap may be passed by a change or two for an instant, never for long.
  private val held    = new java.util.concurrent.ConcurrentLinkedDeque[A]()
  private val size    = new java.util.concurrent.atomic.AtomicInteger
  private val dropped = new java.util.concurrent.atomic.LongAdder

  /** `changes` appended, the oldest let go past the capacity. */
  def offer(changes: Iterable[A]): Unit = changes.foreach { change =>
    held.addLast(change)
    if size.incrementAndGet() > capacity && Option(held.pollFirst()).isDefined then { size.decrementAndGet(); dropped.increment() }
  }

  /** Everything held, oldest first, and how many were let go since the last drain; the feed empty after. */
  def drain(): ChangeFeed.Drained[A] = {
    val all = Vector.newBuilder[A]
    Iterator.continually(Option(held.pollFirst())).takeWhile(_.isDefined).flatten.foreach { next => size.decrementAndGet(); all += next }
    ChangeFeed.Drained(all.result(), dropped.sumThenReset())
  }
}

object ChangeFeed {
  /** One drain: the changes, oldest first, and how many were let go before it could read them. */
  final case class Drained[A](changes: Vector[A], dropped: Long)
}
