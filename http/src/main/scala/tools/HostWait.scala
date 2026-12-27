package tools

import scala.concurrent.duration.*

/**
 * How a pacing layer meets a wait for a host it cannot skip -- [[PacedHttpFetch]]'s slot, [[ThrottledHttpFetch]]'s
 * shared 429 pause: a wait within `horizon` is waited out on `sleep`; one further off is NOT waited for. The request
 * fails fast as the host's breaker does, a [[CircuitOpenException]] naming when to come back, so a queue task gives its
 * attempt back and is dispatched again then (`HandlerOutcome.Deferred`) instead of parking one of the pool's threads
 * behind the pause. The pause itself is the layer's, shared by every caller; this decides only how a caller meets it.
 *
 * Which callers park and which come back later is the composition root's choice, one per chain
 * (`HttpWiring.hostWaitFor`), never a sniff of the calling thread: [[parked]] where the callers are mid-way through a
 * unit of work on threads that cost nothing to park, [[deferredPast]] where they are queue tasks on the pool's bounded
 * platform threads.
 */
final class HostWait private (val horizon: Duration, sleep: Long => Unit) {

  /** Wait `waitMs` for `host` when it is within the horizon; past it, throw the [[CircuitOpenException]] that says to
   *  come back in `waitMs`, `reason` naming what holds the host. */
  def await(host: String, waitMs: Long, reason: String): Unit =
    if waitMs <= 0L then ()
    else if waitMs.millis > horizon then throw new CircuitOpenException(host, waitMs, Some(reason))
    else sleep(waitMs)
}

object HostWait {

  /** Every wait waited out, however long: the caller's thread parks for it. */
  def parked(sleep: Long => Unit): HostWait = new HostWait(Duration.Inf, sleep)

  /** A wait up to `horizon` waited out; a longer one turned back as a [[CircuitOpenException]]. */
  def deferredPast(horizon: FiniteDuration, sleep: Long => Unit): HostWait = new HostWait(horizon, sleep)
}
