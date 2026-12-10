package services.freshness

import models.TmdbId

import scala.concurrent.duration.*

/** The kinds of network-touching work whose recency we track so a scheduler can
 *  skip it when it was done recently enough. Each kind owns a short `label` that
 *  prefixes its [[FreshnessStore]] key (e.g. `imdb|<documentId>`), so the label must
 *  stay stable — it's the on-disk key shape, not just a display string. */
sealed trait FreshnessKind {
  def label: String

  /** The tmdbId-keyed dedup/freshness key of this kind, `<label>|tmdb:<id>`, in ONE place. Four stores key on this exact
   *  string — freshness, the task queue's dedup, the rating cadence and the enrichment-attempt log — and the /debug page
   *  joins all four on it, so a second spelling would not fail to compile: it would silently show an empty history. */
  def tmdbKey(tmdbId: TmdbId): String = s"$label|tmdb:$tmdbId"
}

object FreshnessKind {
  case object CinemaScrape  extends FreshnessKind { val label = "scrape"  }
  case object DetailEnrich  extends FreshnessKind { val label = "detail"  }
  case object TmdbResolve   extends FreshnessKind { val label = "tmdb"    }
  case object ImdbRating    extends FreshnessKind { val label = "imdb"    }
  case object FilmwebRating extends FreshnessKind { val label = "fw"      }
  case object RtRating      extends FreshnessKind { val label = "rt"      }
  case object McRating      extends FreshnessKind { val label = "mc"      }

  val all: Seq[FreshnessKind] =
    Seq(CinemaScrape, DetailEnrich, TmdbResolve, ImdbRating, FilmwebRating, RtRating, McRating)

  def byLabel(s: String): Option[FreshnessKind] = all.find(_.label == s)
}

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
    case DetailEnrich  => Some(6.hours)
    case ImdbRating    => Some(4.hours)
    case FilmwebRating => Some(4.hours)
    case RtRating      => Some(4.hours)
    case McRating      => Some(4.hours)
    case TmdbResolve   => None // permanent — see the missing-id reaper
  }
}
