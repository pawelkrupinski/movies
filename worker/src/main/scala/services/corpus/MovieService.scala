package services.corpus

import scala.util.Try

import clients.TmdbClient
import models.FreshnessKind
import models.{CacheKey, StoredMovieRecord, TmdbId}
import models.{MovieRecord, TitleSearch}
import play.api.Logging
import services.events.EventBus
import models.ImdbIdMissing
import services.freshness.FreshnessStore
import services.identity.vocabulary.Hit
import services.movies.*
import services.tasks.RatingTasks

/**
 * The films' TMDB side, as the identity projection writes it: a film's details fetched BY ID for a
 * film new to its record ([[withFilmDetails]]), built into the record by [[TmdbResolution.resolved]] (pure, over what TMDB answered) —
 * cinema data and, for the same film, ratings carried forward — and the announcements that follow a
 * (re)identified film: `ImdbIdMissing` when TMDB has no IMDb cross-reference, so `ImdbIdResolver`
 * recovers the id, and its rating tasks enqueued now rather than at the `EnrichmentReaper`'s next tick.
 * Which film a listing is, is the identity model's to decide; nothing here searches.
 */
class MovieService(
  cache: MovieCache,
  bus:   EventBus,
  tmdb:  TmdbClient,
  // Where the row's TMDB-resolution TIME is stamped (FreshnessKind.TmdbResolve),
  // so `RatingWork` can measure how long after resolution each site's first
  // rating attempt fired (the EnrichmentReaper first-pass latency metric).
  // Production injects the SHARED store the rating handlers read; a spec hands in a throwaway
  // in-memory one (the stamp is observability, not correctness).
  freshness: FreshnessStore,
  // Immediately enqueue a freshly-identified film's due rating tasks (see
  // `announceResolvedNewMovie`) so its ratings don't wait for the
  // `EnrichmentReaper`'s next tick. Default no-op for tests/scripts without a task
  // queue; production passes `RatingEnqueuer.enqueueDueFor` (the SAME enqueuer the
  // reaper walks the corpus with).
  enqueueNewcomerRatings: (CacheKey, MovieRecord) => Unit = (_, _) => (),
  // Re-fetch EVERY rating source for a re-identified film, ignoring the adaptive cadence:
  // the projection builds its record afresh, but the rating freshness stamps survive — so
  // the reaper would judge each source "recently checked" and leave the film rating-less.
  // Default no-op; production passes the shared `RatingEnqueuer.enqueueDueFor(..., force = true)`.
  forceRatingRefresh: (CacheKey, MovieRecord) => Unit = (_, _) => (),
  // Stamps the resolution time the rating-latency metric reads.
  clock:                java.time.Clock
) extends Logging {

  /** Pure cache lookup — never blocks, never schedules. */
  def get(title: String, year: Option[Int]): Option[MovieRecord] =
    cache.get(cache.keyOf(title, year))

  /** Snapshot of every cached enrichment — for debug tooling. */
  def snapshot(): Seq[StoredMovieRecord] = cache.snapshot()

  /** Reload the positive cache from Mongo. Returns the number of rows loaded.
   *  Wired to the `/debug/rehydrate` admin endpoint; useful when Mongo has
   *  been edited out-of-band and the in-memory cache needs to catch up. */
  def rehydrate(): Int = cache.rehydrate()

  /** Announce a film newly identified, or identified as another film: stamp its resolution time
   *  (for the first-rating delay metric), kick IMDb-id recovery for a TMDB film TMDB gave no IMDb id (`ImdbIdMissing`
   *  → `ImdbIdResolver`), and IMMEDIATELY enqueue the now-eligible rating tasks (`enqueueNewcomerRatings`)
   *  so its ratings don't wait for the `EnrichmentReaper`'s next tick. A film TMDB has no record of carries the IMDb id
   *  the identity resolver's fallback source gave it, if any (`ResolverDecision.fallback`) — never one a title search
   *  guessed — so its ratings, IMDb's among them, are enqueued as they stand. */
  def announceResolvedNewMovie(key: CacheKey, record: MovieRecord): Unit =
    if record.tmdbId.isDefined then {
      publishTmdbOutcome(key, record)
      enqueueNewcomerRatings(key, record)
    } else enqueueNewcomerRatings(key, record)

  /** Announce a film an identity projection wrote under a new TMDB answer. The projection builds
   *  such a record afresh, without the ratings its former identity held, so — as after a forced
   *  re-resolve — every rating source's schedule restarts: stamps a TMDB-less film left under its
   *  title key would otherwise read fresh and leave the rebuilt record unrated until they lapse. */
  def announceReidentified(key: CacheKey, record: MovieRecord): Unit = {
    forceRatingRefresh(key, record)
    announceResolvedNewMovie(key, record)
  }

  // Publish the post-resolution event so the rating refreshers re-run for the
  // row off the existing event chain.
  private def publishTmdbOutcome(finalKey: CacheKey, movieRecord: MovieRecord): Unit = {
    // Stamp WHEN this row resolved (keyed by the immutable tmdbId) so the rating
    // handler can measure the resolved → first-rating-attempt delay per site.
    movieRecord.tmdbId.foreach(id => freshness.markFresh(RatingTasks.tmdbResolvedAtKey(id), FreshnessKind.TmdbResolve, clock.instant()))
    val publication = MovieService.publicationOf(finalKey, movieRecord, cache.normalizer)
    logger.info(publication.line)
    publication.missing.foreach(bus.publish)
  }

  /** The title searches measured for `row`'s film `tmdbId` ([[TmdbResolution.measuredSearches]]), over live yearless searches
   *  in TMDB's own order (each query asked once). A title whose searches all failed is simply not measured. */
  private def measureTitleSearches(tmdbId: TmdbId, row: MovieRecord, carried: Seq[TitleSearch]): Seq[TitleSearch] = {
    val asked = scala.collection.mutable.HashMap.empty[String, Option[Seq[Hit]]]
    val search: String => Option[Seq[Hit]] = query => asked.getOrElseUpdate(query,
      tools.WarnedRead.option(logger, s"TMDB title search \"$query\"")(tmdb.searchAsRanked(query)).flatten.map(_.map(r => Hit(r.id, r.title, r.originalTitle, r.releaseYear, r.popularity))))
    TmdbResolution.measuredSearches(tmdbId, row, carried, search)
  }

  /** Offer one row's ratings to the enqueuer, addressed by `(title, year)`.
   *
   *  Exists because `CacheKey` is `private[services]`, so a caller outside the
   *  package cannot name a row. The
   *  fixture harness stands in for `EnrichmentReaper`'s tick, and without this it had
   *  to restate the reaper's eligibility itself — which is precisely how it came to
   *  gate every rating source on `tmdbId` while production gates IMDb on an `imdbId`
   *  and Filmweb on `tmdbId OR filmwebUrl`. Handing the row to the real enqueuer keeps
   *  that judgement in one place. */
  def enqueueRatingsFor(title: String, year: Option[Int]): Unit =
    cache.get(cache.keyOf(title, year)).foreach(record =>
      enqueueNewcomerRatings(cache.keyOf(title, year), record))

  /** `existing` carrying TMDB film `tmdbId`'s details — fetched BY ID, never a search — through the
   *  builder a resolution writes with, ratings and cinemas carried forward. `None` when TMDB could
   *  not answer. What the identity projection (phase 5) fills a film the resolver named with: everything TMDB is
   *  asked is read first ([[fetched]], from `existing` as it stands), then the record is built from it
   *  and `existing` alone ([[TmdbResolution.resolved]], pure). */
  def withFilmDetails(existing: MovieRecord, tmdbId: TmdbId): Option[MovieRecord] =
    fetched(tmdbId, existing).map(TmdbResolution.resolved(_, existing, tmdb.language))

  /** What TMDB answers for film `tmdbId`, the cross-reference ids falling back to `row`'s when TMDB answers that it has
   *  none. When TMDB does not answer at all (an outage, a rate limit, a timeout — not
   *  [[services.tasks.TaskWorker.failedDefinitively]]) nothing is applied: details without the film's ids would read as
   *  a film with none, and never be asked for again. */
  private def fetched(tmdbId: TmdbId, row: MovieRecord): Option[TmdbResolution.Fetched] =
    tmdb.fullDetails(tmdbId).flatMap { details =>
      TmdbResolution.answeredIds(Try(tmdb.externalIds(tmdbId)), row).map { ids =>
        TmdbResolution.Fetched(tmdbId, ids, details, tmdb.englishTitle(tmdbId),
          measureTitleSearches(tmdbId, row, TmdbResolution.carriedSearches(row, tmdbId)))
      }
    }
}

object MovieService {

  /** What a TMDB match says once published: its log line, and the [[ImdbIdMissing]] that kicks id recovery when the row has no IMDb id. */
  private[corpus] final case class Publication(line: String, missing: Option[ImdbIdMissing])

  /** The publication of `record` matched to `finalKey`. With an imdbId nothing is left to recover (the EnrichmentReaper picks
   *  the row's ratings up on its next due pass). Without one, IMDb's suggestion endpoint sees the cleaned-up form when TMDB
   *  shipped no originalTitle, so accessibility-decorated rows ("Kino bez barier: Freak Show (AD)") query IMDb as just
   *  "Freak Show"; TMDB's originalTitle, when present, is already canonical and needs no stripping. */
  private[corpus] def publicationOf(finalKey: CacheKey, record: MovieRecord, normalizer: services.titles.TitleNormalizer): Publication = {
    val matched = s"TMDB: '${finalKey.cleanTitle}' (${finalKey.year.fold("?")(v => s"$v")}) → matched tmdbId=${record.tmdbId.fold("—")(v => s"$v")}"
    record.imdbId match {
      case Some(id) => Publication(s"$matched imdbId=$id", None)
      case None =>
        val searchTitle = RatingTasks.searchTitleOf(finalKey, record, normalizer)
        Publication(s"$matched (no IMDb cross-reference yet); publishing ImdbIdMissing(search='$searchTitle')",
          Some(ImdbIdMissing(finalKey.cleanTitle, finalKey.year, searchTitle)))
    }
  }
}
