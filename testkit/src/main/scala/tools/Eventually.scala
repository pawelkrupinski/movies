package tools

import scala.annotation.tailrec
import scala.util.{Failure, Success, Try}

/** Tiny polling helpers for tests that exercise event-driven async work — a change
 *  stream, a cursor fan-out, a worker-pool dispatch — where the assertion needs a
 *  small window to settle rather than being true the instant the write returns. */
object Eventually {
  /** Retry `check` until it passes or `timeoutMs` elapses. Re-throws the LAST failure
   *  when the deadline hits, so the caller's own assertion failure is what's reported
   *  rather than a generic timeout. Always tries at least once, and the last sleep is
   *  cut short so there is always one try AT the deadline. */
  def eventually(check: => org.scalatest.Assertion,
                 timeoutMs: Long = SpecTimeouts.Settle.toMillis,
                 pollMs: Long = 20): org.scalatest.Assertion = {
    val deadline = System.nanoTime() / 1000000 + timeoutMs
    @tailrec def attempt(): org.scalatest.Assertion = {
      // Only an attempt STARTED at or after the deadline is the last: one that began before it and
      // overran it (a stalled machine) still leaves the try at the deadline owed.
      val startedAt = System.nanoTime() / 1000000
      Try(check) match {
        case Success(passed) => passed
        case Failure(t) =>
          if startedAt >= deadline then throw t
          val remaining = deadline - System.nanoTime() / 1000000
          if remaining > 0 then Thread.sleep(math.min(pollMs, remaining))
          attempt()
      }
    }
    attempt()
  }

  /** Poll `probe` until it holds or `timeoutMs` elapses, returning whatever it last
   *  read rather than throwing — for a spec that wants to fold the outcome into its
   *  own `withClue`/assertion instead of taking `eventually`'s generic failure. Was
   *  reimplemented inline, slightly differently, in three separate `it/` specs before
   *  this became the one copy. */
  def poll(timeoutMs: Long = SpecTimeouts.Settle.toMillis, pollMs: Long = 100)(probe: => Boolean): Boolean = {
    val deadline = System.nanoTime() / 1000000 + timeoutMs
    var ok = probe
    while !ok && System.nanoTime() / 1000000 < deadline do { Thread.sleep(pollMs); ok = probe }
    ok
  }
  /** Block until a change stream demonstrably DELIVERS, by making changes until one
   *  comes back, then assert it did.
   *
   *  A `watch` subscribes and returns; the cursor opens asynchronously (the server-side
   *  open completes later, in `onSubscribe`). So a write issued right after it returns can
   *  beat the cursor open, and an event nobody was listening for is simply gone — after
   *  which the latch the test is really about can only time out. A fixed `Thread.sleep` is
   *  a guess at that window, and it makes a slow runner look exactly like the bug a spec
   *  exists to catch.
   *
   *  `change(n)` MUST make a genuinely different write each pass — `n` is there to vary
   *  it — or the loop stops owing itself an event and spins to the deadline.
   *
   *  `fired` is by-name and re-checked every pass; pass something that waits about a
   *  [[SpecTimeouts.Pace]] (`latch.await(SpecTimeouts.Pace.toMillis, MILLISECONDS)`, `poll(SpecTimeouts.Pace.toMillis)(…)`),
   *  so the loop paces itself. */
  def awaitStreamLive(what: String, fired: => Boolean, timeoutMs: Long = SpecTimeouts.Settle.toMillis)(change: Int => Unit): org.scalatest.Assertion = {
    val deadline = System.nanoTime() / 1000000 + timeoutMs
    var passes   = 0
    var live     = false
    while !live && System.nanoTime() / 1000000 < deadline do {
      passes += 1
      change(passes)
      live = fired
    }
    import org.scalatest.Assertions.{assert, withClue}
    withClue(s"the change stream never delivered $what, so nothing after it is testing what it claims to: ")(assert(live))
  }
}
