package services.tasks

import java.time.Instant

import scala.util.control.NonFatal

import services.cinemas.common.{CinemaScrapeRunner, CinemaScraper}

/**
 * One unchunked cinema's scrape, run through `CinemaScrapeRunner` (which also enqueues any deferred
 * per-film detail tasks), and its outcome recorded: stamped with the runway its listing leaves and its
 * cost on success; on failure left un-stamped for the reaper to retry at its cadence, until
 * [[ScrapeFreshnessPolicy]] parks it.
 *
 * @param costs where a plain scrape records its cost (one task) for the cost-spaced schedule; a chunked
 *              venue's is recorded by the planner, which knows its fan-out.
 */
final class PlainCinemaScrape(
  runner:  CinemaScrapeRunner,
  outcome: ScrapeFreshnessPolicy,
  pages:   GonePageScrapePolicy,
  costs:   ScrapeCostStore,
  // Times the scrape for its failure line: the root's monotonic stopwatch.
  stopwatch: tools.Stopwatch
) {

  /** Scrape `scraper`'s venue under the scrape key `key`, the scrape's start being `now`. A failure is reported and recorded, never raised. */
  def run(key: String, scraper: CinemaScraper, now: Instant): Unit = {
    val t0 = stopwatch.start()
    try {
      outcome.scraped(key, scraper.cinema, runner.run(scraper), now)
      costs.recordScrape(scraper.cinema, tasks = 1)
    } catch {
      // A stop's interrupt is no failed scrape of the venue: it reaches the dispatch, which hands the task back.
      case NonFatal(e: Exception) =>
        pages.reportScrapeFailure(scraper.cinema, e, now, t0.millis)
        // Left stale → the reaper re-enqueues on its next tick, until the retry
        // budget is spent and the policy parks it on the normal window instead.
        outcome.failed(key, now, Some(e))
    }
  }
}
