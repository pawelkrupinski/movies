package services.freshness

import models.FreshnessKind

import scala.concurrent.duration.*

/**
 * How long each kind of work stays "fresh" — i.e. how long after doing it we may
 * skip redoing it. A `None` TTL means **permanent**: once recorded it never goes
 * stale (TMDB resolution is effectively immutable once found; rows still missing
 * a resolution are retried by a separate missing-id reaper, not by re-resolving
 * resolved rows).
 *
 * Values match the cadence the worker ran before the queue existed: the four
 * rating sources were re-fetched on a 4h periodic walk, so their TTL is 4h —
 * the difference is that the walk is now *gated* (a row refreshed inside the
 * window is skipped instead of re-fetched unconditionally). Detail enrichment
 * (6h) and the cinema scrape window are new freshness windows the queue
 * introduces. The scrape TTL is the dominant lever on the worker's Mongo write
 * rate (each pass that finds a real change writes through to `movies` and
 * cascades to the read model), so it's tunable via `KINOWO_SCRAPE_FRESHNESS_MINUTES`
 * and defaults to 60min — long enough that the ~290-cinema corpus's steady scrape
 * rate (corpus / window) sits below the shared-cpu-4x baseline CPU entitlement, so
 * CPU credit rebuilds during active hours instead of pinning at the floor (measured
 * 2026-07-03: at 30min the daytime scrape+enrich load kept credit floored, and a
 * fresh ~17k post-deploy grant drained back to the floor in ~30 min). 60min still
 * keeps showtimes current for a listings app (showtimes don't change minute-to-
 * minute) while halving the dominant CPU/write driver. It applies uniformly to
 * EVERY cinema (Multikino included, now that it's on a flat-fee residential proxy
 * rather than per-request Zyte — no reason to scrape it less).
 */
object Freshness {
  private val DetailEnrichTtl = 6.hours
  private val RatingTtl = 4.hours
  import FreshnessKind._

  /** The compiled-in cinema-scrape freshness window. */
  val DefaultScrapeTtl: FiniteDuration = 60.minutes

  /** [[DefaultScrapeTtl]] as the `KINOWO_SCRAPE_FRESHNESS_MINUTES` knob's default — the value
   *  the worker's root resolves and the scrape cadence (`VenueCadenceStore`, `DueWindow`) and
   *  the landing guard's grace run on. */
  val DefaultScrapeFreshness: settings.ScrapeFreshness = settings.ScrapeFreshness(DefaultScrapeTtl)

  def ttlFor(kind: FreshnessKind): Option[FiniteDuration] = kind match {
    // The compiled-in window: no `isFresh` caller asks about scrapes (the cadence
    // runs on the wiring's resolved `ScrapeFreshness` via DueWindow instead).
    case CinemaScrape  => Some(DefaultScrapeTtl)
    case DetailEnrich  => Some(DetailEnrichTtl)
    case ImdbRating    => Some(RatingTtl)
    case FilmwebRating => Some(RatingTtl)
    case RtRating      => Some(RatingTtl)
    case McRating      => Some(RatingTtl)
    case TmdbResolve   => None // permanent — see the missing-id reaper
  }
}
