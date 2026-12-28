package services.cinemas.common

import java.time.Clock

import scala.util.control.NonFatal

import models.{CinemaMovie, VenueClock}
import services.{ListingThinness, UptimeRecorder}

/**
 * Decorator that records a scrape's *outcome* against the `UptimeMonitor`
 * under `cinema.displayName`, classifying the final result of the tick:
 *
 *  - threw  → a failure (a red bar). The exception propagates unchanged, so
 *             the caller's existing handling is untouched. Only `NonFatal`
 *             throws are recorded; OOM / VM errors pass straight through.
 *  - parsed cleanly but yielded zero screenings → an empty (a white "no
 *             screenings" bar). A cinema that's up but silently returning
 *             nothing — an upstream layout change, an empty repertoire page —
 *             is a real failure mode a green bar would hide.
 *  - any screenings → a success (a green bar), marked `thin` when none of them
 *             falls in the near term ([[NearTermProgramme]]).
 *
 * Wrapped OUTSIDE `RetryingCinemaScraper`, so the failed attempts a retry
 * recovers from never reach here — only the tick's final outcome is recorded.
 * Splitting record from retry is what lets `SourceFallbackScraper` slot
 * between the two and record the outcome it actually served (incl. the
 * "served via Filmweb" flag) instead of the primary's failure.
 */
class UptimeRecordingScraper(
  delegate: CinemaScraper,
  monitor:  UptimeRecorder,
  listener: ScrapeOutcomeListener = ScrapeOutcomeListener.NoOp,
  clock:    Clock
) extends DelegatingCinemaScraper(delegate) with play.api.Logging {

  // Forward the tick's outcome to the listener alongside the monitor stamp,
  // defensively — a cross-cutting watcher must never drop a cinema from the cache.
  private def notifyOutcome(outcome: ScrapeOutcome): Unit =
    try listener.onOutcome(cinema, outcome)
    catch { case NonFatal(e) => logger.warn(s"the outcome listener for ${cinema.displayName} failed: ${e.getMessage}", e) }

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val t0 = tools.Stopwatch.start()
    val result =
      try delegate.fetch()
      catch {
        case NonFatal(t) =>
          monitor.recordFailure(cinema.displayName, UptimeRecordingScraper.errorLabel(t))
          notifyOutcome(ScrapeOutcome.Failure)
          throw t
      }
    recorded(UptimeRecordingScraper.outcomeOf(result), t0.millis, NearTermProgramme.thinness(result, new VenueClock(clock).nowAt(cinema, clock.getZone)))
    result
  }

  /** The answered tick's `outcome` stamped on the monitor -- a success marked `thin` when it held nothing near -- and
   *  told the listener. */
  private def recorded(outcome: ScrapeOutcome, ms: Long, thin: ListingThinness): Unit = {
    if outcome == ScrapeOutcome.Empty then monitor.recordEmpty(cinema.displayName, ms)
    else monitor.recordSuccess(cinema.displayName, ms, thin = thin)
    notifyOutcome(outcome)
  }
}

object UptimeRecordingScraper {
  /** An answered tick's outcome: empty when its films hold no screening, else a success. */
  def outcomeOf(result: Seq[CinemaMovie]): ScrapeOutcome =
    if result.iterator.map(_.showtimes.size).sum == 0 then ScrapeOutcome.Empty else ScrapeOutcome.Success

  /** Compact `ClassName: message` label (capped at 1000 chars) for the uptime
   *  errors list. A `FallbackHttpFetch` message nests one line per backend
   *  (each repeating the full request URL), so a 200-char cap used to chop
   *  the label before any backend's actual status code appeared — every
   *  Cineworld failure recorded as a bare, useless "HttpStatusException: ". */
  def errorLabel(t: Throwable): String =
    s"${t.getClass.getSimpleName}: ${Option(t.getMessage).getOrElse("")}".take(1000)
}
