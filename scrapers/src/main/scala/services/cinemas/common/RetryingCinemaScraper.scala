package services.cinemas.common

import scala.concurrent.duration.*

import models.CinemaMovie
import tools.RetryWithBackoff

/**
 * Decorator that wraps any `CinemaScraper.fetch()` with attempt-bounded
 * retry-with-backoff. One short upstream blip per refresh tick (a 5xx, a
 * dropped connection, a parser throwing on a momentarily-broken HTML
 * block) becomes a transient hiccup instead of a missing-cinema gap in
 * the cache.
 *
 * Composition layering: most cinemas have *no* retry logic of their own
 * — this is the first line of defense. Multikino does have an internal
 * session-handling retry plus the proxy leg's session warm-up, so the outer
 * retry only fires if every inner layer is exhausted. That's fine: extra
 * coverage in the worst case, no extra calls in the happy path.
 *
 * Retry ONLY — recording the scrape's *outcome* against the `UptimeMonitor`
 * is `UptimeRecordingScraper`'s job, wrapped OUTSIDE this. Keeping the two
 * concerns apart lets a third decorator (`SourceFallbackScraper`) sit
 * between them and substitute the outcome it actually served. A scrape that
 * recovers within the tick simply returns its data here; the failed attempts
 * a retry swallowed never reach the recorder, so they don't stamp a yellow
 * bar.
 *
 * Constructor knobs default to the same values as `RetryWithBackoff` —
 * 3 attempts × 1s initial backoff — which is the right shape for cinema
 * fetches that normally take 1–10s and rarely need more than one retry to
 * recover.
 */
class RetryingCinemaScraper(
  delegate:       CinemaScraper,
  // The wait between attempts: the root's sleep (`tools.Sleep`), a spec's no-op.
  sleep:          Long => Unit,
  maxAttempts:    Int            = 3,
  initialBackoff: FiniteDuration = RetryingCinemaScraper.DefaultInitialBackoff
) extends DelegatingCinemaScraper(delegate) {

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    RetryWithBackoff(
      label          = s"${cinema.displayName} fetch",
      maxAttempts    = maxAttempts,
      initialBackoff = initialBackoff,
      sleep          = sleep
    ) {
      // Each attempt reads into its own ledger: a page that failed on an attempt that then threw
      // says nothing about the attempt that succeeded.
      ListingReads.attempt(delegate.fetch())
    }
}

object RetryingCinemaScraper {
  private val DefaultInitialBackoff = 1.second
}
