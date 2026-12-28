package services.refresh

import models.TmdbId
import services.enrichment.CacheRefresher
import services.movies.MovieCache
import services.resolution.ResolutionCache
import services.tasks.{BulkRefreshResult, RefreshableSource}

/**
 * A rating source's rows refreshed for given TMDB film ids: every film row the cache holds under one of them has the
 * source's memoised resolution forgotten (`links`, as the `/tasks` button forgets them all — else the refresh re-derives
 * from the very answer it exists to re-check) and is re-checked as the source's full-corpus walk re-checks a row
 * (`CacheRefresher.recheck`): a URL-keyed source (Metacritic, RT, Filmweb) derives the row's URL again, so a wrong one
 * is replaced, then reads the score off it. Each write moves the row and so its projection, and each moved badge is
 * told to the adaptive cadence, as the full-corpus walk tells it.
 *
 * A row whose refresh throws (the site down for it, a page that will not parse) counts as failed and the rest go on, as
 * in the full-corpus walk: one row's failure ending the task left the rows after it unasked and reported nothing of
 * the ratings already moved, and the queue's retry forgot and fetched every row again.
 */
final class RatingRefreshSource(val name: String, refresher: CacheRefresher, cache: MovieCache, links: ResolutionCache)
    extends RefreshableSource {
  val keys: String = "TMDB film ids"

  def refresh(keys: Seq[String]): BulkRefreshResult = {
    val films   = keys.flatMap(_.toIntOption).map(TmdbId(_)).toSet
    val entries = cache.entries
    val rows    = entries.filter { case (_, record) => record.tmdbId.exists(films) }
    rows.foreach { case (key, _) => links.forget(key.cleanTitle) }
    RatingRefreshSource.report(films, entries.flatMap(_._2.tmdbId).toSet, rows.size, refresher.recheck(rows))
  }
}

object RatingRefreshSource {
  /** What the refresh of `films` came to: `rows` re-checked, `result` their tally, and the films no row of the cache
   *  (whose films are `held`) holds named. */
  def report(films: Set[TmdbId], held: Set[TmdbId], rows: Int, result: BulkRefreshResult): BulkRefreshResult = {
    val moved   = result.changed.getOrElse(0)
    val failed  = result.failed.getOrElse(0)
    val missing = (films -- held).toSeq.sorted
    BulkRefreshResult.counts(walked = rows, changed = moved, discovered = result.discovered.getOrElse(0), failed = failed,
      message = s"$rows rows of ${films.size} films refreshed, $moved ratings moved" +
        (if failed == 0 then "" else s", $failed failed") +
        (if missing.isEmpty then "" else s"; no row holds ${missing.mkString(",")}"))
  }
}
