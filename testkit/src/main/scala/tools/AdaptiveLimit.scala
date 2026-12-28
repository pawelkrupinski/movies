package tools

import java.util.concurrent.Semaphore
import java.util.concurrent.atomic.AtomicInteger

/** At most `limit` holders at once, the limit HALVED (never below one) when the other side says slow down. The one
 *  gate behind a throttled host's reads and a paced backfill's workers: a [[Semaphore]] of the limit's permits, which a
 *  halving shrinks (a holder past the new limit keeps its permit; the next acquire waits until enough are released). */
final class AdaptiveLimit(start: Int) {
  private final class Permits(permits: Int) extends Semaphore(permits) { def shrink(by: Int): Unit = reducePermits(by) }

  private val initial = math.max(1, start)
  private val permits = new Permits(initial)
  private val allowed = new AtomicInteger(initial)

  def acquire(): Unit = permits.acquireUninterruptibly()
  def release(): Unit = permits.release()

  /** The limit now. */
  def current: Int = allowed.get

  /** Halve the limit, never below one; answers the limit now. */
  @scala.annotation.tailrec
  def halve(): Int = {
    val before = allowed.get
    val after  = math.max(1, before / 2)
    if allowed.compareAndSet(before, after) then { permits.shrink(before - after); after } else halve()
  }
}
