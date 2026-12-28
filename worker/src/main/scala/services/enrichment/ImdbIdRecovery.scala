package services.enrichment

import models.{CacheKey, ImdbId}
import models.MovieRecord
import play.api.Logging
import services.evidence.LatestTitleYear
import services.movies.MovieCache

/**
 * Recovers one row's missing IMDb id: the id the ladder names ([[ImdbIdLadder]]), written back to the cached row —
 * from where the `EnrichmentReaper` picks up the now-eligible IMDb rating on its next pass (no rating event is fired).
 * The id write is the only effect.
 *
 * No-op when the row already carries an imdbId (a stale event raced with another resolver), has no TMDB id (its IMDb id
 * is the identity resolver's fallback source's to give), or when the search returns nothing — we'd rather leave the row
 * imdbId-less than guess a wrong id. A lookup that FAILED throws ([[ImdbIdResolver]] retries it).
 */
final class ImdbIdRecovery(cache: MovieCache, ladder: ImdbIdLadder, clock: java.time.Clock) extends Logging {

  def resolve(title: String, year: Option[Int], searchTitle: String): Unit = {
    val now = clock.instant() // the recovery's one read of the time, its year and its lookups' (CLAUDE.md, "Read once")
    given LatestTitleYear = LatestTitleYear.at(now)
    val key = cache.keyOf(title, year)
    cache.get(key).filter(ImdbIdRecovery.recoverable).foreach { record =>
      logger.info(s"IMDb-id: looking up '${key.cleanTitle}' (${key.year.fold("?")(_.toString)}) [search='$searchTitle']")
      val found   = ladder.lookupId(ImdbIdQuery.of(searchTitle, year, record), now)
      val outcome = ImdbIdRecovery.decide(found, key, record, found.fold(Nil)(_ => cache.entries), searchTitle)
      outcome.write.foreach(cache.putIfPresent(key, _))
      if outcome.refused then logger.warn(outcome.message) else logger.info(outcome.message)
    }
  }
}

object ImdbIdRecovery {

  /** What a search answer comes to: the line to log, whether it is a refusal, and the row write it asks for. */
  final case class Outcome(message: String, refused: Boolean, write: Option[MovieRecord => MovieRecord])

  /** Only a TMDB film TMDB gave no IMDb id: a film TMDB has no record of takes its IMDb id from the identity
   *  resolver's fallback source (`ResolverDecision.fallback`), on every fact it publishes, never from a title search. */
  def recoverable(record: MovieRecord): Boolean = record.imdbId.isEmpty && record.tmdbId.isDefined

  /** The outcome of `found` for `record` at `key`, `rows` being the cache's entries (read when the search found an id). */
  def decide(found: Option[ImdbId], key: CacheKey, record: MovieRecord,
             rows: Iterable[(CacheKey, MovieRecord)], searchTitle: String): Outcome = {
    val label = s"'${key.cleanTitle}' (${key.year.fold("?")(_.toString)})"
    found match {
      case Some(id) if heldByAnotherFilm(id, key, record, rows) =>
        Outcome(s"IMDb-id: $label → $id refused: another film already holds it [search='$searchTitle']", refused = true, None)
      // putIfPresent so a concurrent `cache.invalidate` between the lookup and the write-back can't resurrect the
      // row; and only over the id the search started from (none), so an id another writer (TMDB's resolution)
      // landed while the search was out stays.
      case Some(id) => Outcome(s"IMDb-id: $label → resolved $id", refused = false, Some(_.withImdbIdIfMissing(id)))
      case None     => Outcome(s"IMDb-id: $label → no match [search='$searchTitle']", refused = false, None)
    }
  }

  /** Whether a row other than `key`'s — and not the same TMDB film — already carries `id`. Two
   *  films sharing an imdbId show one's ratings on the other, so the second never takes it. */
  private def heldByAnotherFilm(id: ImdbId, key: CacheKey, record: MovieRecord, rows: Iterable[(CacheKey, MovieRecord)]): Boolean =
    rows.exists { case (other, row) =>
      other != key && row.imdbId.contains(id) && !(record.tmdbId.isDefined && row.tmdbId == record.tmdbId)
    }
}
