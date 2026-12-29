package clients.tools

import java.util.concurrent.atomic.AtomicInteger

import tools.GetOnlyHttpFetch

/** A GET-only fetch that answers `answer(url)` after lingering until another request is in flight (or a second passes), and
 *  keeps the most requests it ever had in flight at once: callers that took turns never overlap, so [[mostInFlight]]
 *  says whether a pool really asked side by side, or a throttle really held its limit. `answer` may throw. */
class OverlapProbeFetch(answer: String => String) extends GetOnlyHttpFetch {
  private val inFlight = new AtomicInteger
  private val most     = new AtomicInteger

  /** The most requests in flight at once so far. */
  def mostInFlight: Int = most.get

  /** Forgets the overlap so far, for a spec that measures a later stretch only. */
  def resetOverlap(): Unit = most.set(0)

  override def get(url: String): String = {
    most.accumulateAndGet(inFlight.incrementAndGet(), math.max)
    try {
      val until = System.nanoTime() + 1_000_000_000L
      while inFlight.get < 2 && System.nanoTime() < until do Thread.onSpinWait()
      most.accumulateAndGet(inFlight.get, math.max)
      answer(url)
    } finally { inFlight.decrementAndGet(); () }
  }
}
