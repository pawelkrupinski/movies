package services.enrichment

import java.util.concurrent.atomic.AtomicInteger

import scala.util.Try

import models.{CacheKey, MovieRecord}
import services.movies.MovieCache
import services.tasks.BulkRefreshResult

/**
 * IMDb rating maintenance — the IMDb side of the `*Ratings` pattern.
 *
 * Two refresh paths (both driven by the queue):
 *   1. **Per-row refresh** (`refreshOne`): the `RatingHandler` runs this for
 *      one row once its TMDB stage has produced an `imdbId`.
 *   2. **Full-corpus refresh** (`refreshAll`): the operator-triggered bulk
 *      refresh, and the safety-net the `EnrichmentReaper` enqueues.
 *
 * What a read writes on the row is [[ImdbRowUpdates]]'s; shared entry points live in [[CacheRefresher]].
 *
 * Not a rating site on [[SiteRatings]]' port: IMDb's link (the id) is another stage's to find, and its walk differs
 * from the sites' in what it walks (rows with an id), keeps (a rating its read lacks), counts (a slot-only change) and
 * forgives (a failed details read).
 */
class ImdbRatings(
  movieCache: MovieCache,
  imdb:  ImdbClient,
  // What a read writes, its country names in the deployment's language (`ImdbRowUpdates`).
  updates: ImdbRowUpdates,
  cadenceRecorder: (CacheKey, Option[Int], Option[String]) => Unit = (_, _, _) => ()
) extends CacheRefresher(movieCache, cadenceRecorder) {

  override protected def sourceName: String = "IMDb"

  // ── Per-row work ───────────────────────────────────────────────────────────

  // Look up the row, refresh the rating via the cheap `lookup` GraphQL call,
  // then fetch the full `details` to populate the SourceData(Imdb) slot
  // (synopsis, director, cast, …). Skips rows without an `imdbId` (TMDB-only —
  // IMDb hasn't cross-referenced the film yet).
  //
  // Neither call is wrapped: a FAILED read propagates to `RatingHandler`, which
  // records the attempt for /debug, leaves freshness and the cadence alone, and
  // lets the queue retry with backoff. Swallowing it here is what made IMDb's
  // 2026-07-30 CDN block look like ~47h of films that simply have no rating.
  // A film IMDb genuinely doesn't rate still returns None — see tools.ReadOutcome.
  protected def refreshOne(key: CacheKey): Option[String] =
    cache.get(key).flatMap(e => e.imdbId.fold(skipWithoutId(key))(id => refreshRow(key, e, id)))

  private def skipWithoutId(key: CacheKey): Option[String] = {
    logger.info(s"IMDb: ${ImdbRatings.label(key)} → no imdbId yet, skipping rating")
    None
  }

  // Write the rating whenever the displayed badge value changed; the details slot writes as soon as its content changes.
  private def refreshRow(key: CacheKey, e: MovieRecord, id: String): Option[String] = {
    val update = updates.of(e, imdb.lookup(id), imdb.details(id))
    logger.info(s"IMDb: ${ImdbRatings.label(key)} $id → ${update.describe(e.imdbRating)}")
    update.writes.foreach(cache.putIfPresent(key, _))
    update.badge
  }

  // ── Full-corpus walk ───────────────────────────────────────────────────────

  /** Walk every cached row with an `imdbId`, refreshing its rating + the
   *  SourceData(Imdb) slot. Skips rows without an `imdbId` (TMDB resolved
   *  them but IMDb hasn't cross-referenced yet — the daily TMDB-retry tick
   *  re-checks those). */
  private[services] def refreshAll(): BulkRefreshResult = {
    val snapshot  = cache.entries
    val startedAt = tools.Stopwatch.start()
    val withImdb  = snapshot.flatMap { case (k, e) => e.imdbId.map((k, e, _)) }
    logger.info(ImdbRatings.startMessage(snapshot.size, withImdb.size))
    val changed = new AtomicInteger(0)
    val failed  = new AtomicInteger(0)
    walkEach("IMDb-refresh", withImdb) { case (key, enrichment, id) =>
      val count = refreshWalked(key, enrichment, id)
      changed.addAndGet(count.changed)
      failed.addAndGet(count.failed)
    }
    val message = ImdbRatings.doneMessage(startedAt.millis, withImdb.size, changed.get, failed.get)
    logger.info(s"IMDb refresh: $message")
    BulkRefreshResult.counts(walked = withImdb.size, changed = changed.get, discovered = 0, failed = failed.get, message = message)
  }

  // A failed read is counted, never thrown: the walk goes on to the next row.
  private def refreshWalked(key: CacheKey, enrichment: MovieRecord, id: String): ImdbRatings.RowCount = {
    val ratingResult  = Try(imdb.lookup(id))
    val detailsResult = Try(imdb.details(id))
    ratingResult.failed.foreach(exception => logger.debug(s"IMDb refresh: $id lookup failed: ${exception.getMessage}"))
    val update = updates.of(enrichment, ratingResult.toOption.flatten, detailsResult.toOption.flatten)
    update.rating.foreach(r => logger.debug(s"IMDb refresh: ${key.cleanTitle} $id ${enrichment.imdbRating.getOrElse("—")} → $r"))
    update.writes.foreach(cache.putIfPresent(key, _))
    update.badge.foreach(badge => recordCadenceChange(key, enrichment.tmdbId, Some(badge)))
    ImdbRatings.count(ratingResult, update)
  }
}

object ImdbRatings {
  /** What one walked row adds to the tick's tallies. */
  final case class RowCount(changed: Int, failed: Int)

  /** Each row counts once: one whose rating read failed is a failure, whatever its slot did. */
  def count(ratingResult: Try[?], update: ImdbRowUpdates.Update): RowCount =
    RowCount(changed = if (ratingResult.isSuccess && update.moves) 1 else 0, failed = if (ratingResult.isFailure) 1 else 0)

  private[enrichment] def label(key: CacheKey): String = s"'${key.cleanTitle}' (${key.year.getOrElse("?")})"

  def startMessage(cached: Int, withImdb: Int): String =
    s"IMDb refresh: starting tick over $withImdb cached row(s) with imdbId" +
      (if (cached > withImdb) s" (skipping ${cached - withImdb} without imdbId)." else ".")

  def doneMessage(tookMillis: Long, walked: Int, changed: Int, failed: Int): String =
    s"tick done in ${tookMillis}ms — $changed changed, $failed failed, ${walked - changed - failed} unchanged."
}
