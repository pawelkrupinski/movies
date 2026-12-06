package services.cinemas.common

import java.util.concurrent.{Callable, ExecutionException, ExecutorService, TimeUnit, TimeoutException}

import models.CinemaMovie
import play.api.Logging
import tools.HostScrapeStats

/**
 * Decorator that bounds a single scrape's wall-clock to an ADAPTIVE budget
 * derived from how long this host's scrapes, and this venue's own, usually take
 * ([[HostScrapeStats]]): `2× the larger rolling median`, clamped. A scrape that overruns is cancelled
 * — its thread interrupted, so it stops pinning a worker slot and burning the
 * shared-cpu credit — and a `TimeoutException` is thrown. The outer
 * `UptimeRecordingScraper` / `SourceFallbackScraper` then records that as a
 * normal failure (a red bar, or a Filmweb fallback for eligible venues), so a
 * cut scrape surfaces on /uptime exactly like any other timeout.
 *
 * Wrapped OUTSIDE `RetryingCinemaScraper` so the budget bounds the ENTIRE
 * scrape — all retries plus their backoff — not one attempt. The throttle
 * incident this guards against was the *aggregate* wall-clock a slow host
 * pinned (Kinoteka's day pages summing to ~30–70s), not one slow request; the
 * per-request timeout in `RealHttpFetch` already bounds individual requests.
 *
 * Only a successful scrape's duration feeds the stats — a cut or thrown scrape
 * never updates the baseline, so a stalling host can't normalise its own
 * stalls. The host key is the delegate's whole `scrapeHosts` set, so a chain's
 * venues share one baseline (see [[HostScrapeStats]]).
 */
class AdaptiveTimeoutScraper(
  delegate: CinemaScraper,
  stats:    HostScrapeStats,
  executor: ExecutorService
) extends DelegatingCinemaScraper(delegate) with Logging {

  /** The stats key: the delegate's whole host set (so all of a chain's venues
   *  pool together), or the cinema name as a fallback for the degenerate case
   *  of a scraper that declares no parseable host. */
  private[cinemas] val hostKey: String =
    if (delegate.scrapeHosts.nonEmpty) delegate.scrapeHosts.toList.sorted.mkString(",")
    else cinema.displayName

  def fetch()(using ListingReads): Seq[CinemaMovie] = {
    val budget = stats.deadlineFor(hostKey, cinema.displayName)
    val t0     = tools.Stopwatch.start()
    // On the executor's thread, the pages still report to this scrape's ListingReads: the task holds the value.
    val task   = executor.submit(new Callable[Seq[CinemaMovie]] {
      override def call(): Seq[CinemaMovie] = delegate.fetch()
    })
    AdaptiveTimeoutScraper.outcome(awaited(task, budget), cinema.displayName, hostKey, budget) match {
      case AdaptiveTimeoutScraper.Outcome.Finished(result) => stats.record(hostKey, cinema.displayName, t0.millis); result
      case failed: AdaptiveTimeoutScraper.Outcome.Failed => abandon(task, failed)
    }
  }

  /** Interrupt the in-flight scrape so it stops holding a worker slot and CPU instead of running on to its own (much
   *  longer) request timeouts (a no-op on one that already finished), and fail with why. */
  private def abandon(task: java.util.concurrent.Future[Seq[CinemaMovie]], failed: AdaptiveTimeoutScraper.Outcome.Failed): Nothing = {
    task.cancel(true)
    failed.warning.foreach(logger.warn(_))
    throw failed.error
  }

  /** What the scrape did within `budget`: its result, or what it threw (or that the wait timed out). */
  private def awaited(task: java.util.concurrent.Future[Seq[CinemaMovie]], budget: scala.concurrent.duration.FiniteDuration): Either[Exception, Seq[CinemaMovie]] =
    try Right(task.get(budget.toMillis, TimeUnit.MILLISECONDS))
    catch { case e: (TimeoutException | ExecutionException) => Left(e) }
}

object AdaptiveTimeoutScraper {

  /** What a scrape within its adaptive budget came to. A [[Failed]] one is raised, after its task is cancelled. */
  enum Outcome {
    case Finished(result: Seq[CinemaMovie])
    case Failed(error: Throwable, warning: Option[String])
  }

  /** The decision over what the wait answered: a timeout is cut (an adaptive-budget `TimeoutException` naming the venue
   *  and host, warned); a scrape that threw is unwrapped so retry and uptime see the real failure, not the wrapper. */
  def outcome(answered: Either[Exception, Seq[CinemaMovie]], venue: String, host: String,
              budget: scala.concurrent.duration.FiniteDuration): Outcome = answered match {
    case Right(result)                   => Outcome.Finished(result)
    case Left(_: TimeoutException)       => Outcome.Failed(
      new TimeoutException(s"$venue scrape exceeded ${budget.toMillis}ms adaptive budget for host $host"),
      Some(s"$venue scrape cut after ${budget.toMillis}ms — host $host exceeded its adaptive budget"))
    case Left(e)                         => Outcome.Failed(Option(e.getCause).getOrElse(e), None)
  }
}
