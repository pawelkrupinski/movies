package integration

import tools.Sleep

import scala.concurrent.duration.*
import scala.util.control.NonFatal

object RetryWithBackoff {

  // 30s default: the live MC/RT probes (MovieSitesIntegrationSpec) hit Cloudflare-
  // fronted sites that 502 / serve a JS challenge in bursts lasting longer than the
  // former 10s budget — `canonicalUrl` swallows a non-2xx as `None`, so a sustained
  // burst collapsed a real `Some(url)` to `None` for the whole window and flaked the
  // build (Metacritic, "Yu-Gi-Oh! The Dark Side of Dimensions"). 30s clears the
  // typical burst while still failing fast on a genuine slug-convention regression.
  def apply[T](
    stopwatch: _root_.tools.Stopwatch,   // the budget is elapsed time, not a date
    totalBudget: FiniteDuration = 30.seconds,
    initialDelay: FiniteDuration = 100.millis,
    sleep: Long => Unit = Sleep.BlockingMillis,
  )(block: => T): T = {
    val started = stopwatch.start()
    var delayMs = initialDelay.toMillis
    while true do {
      try return block
      catch {
        case NonFatal(t) =>
          val remaining = totalBudget.toMillis - started.millis
          if remaining <= 0 then throw t
          sleep(math.min(delayMs, remaining))
          delayMs *= 2
      }
    }
    throw new IllegalStateException("unreachable")
  }
}
