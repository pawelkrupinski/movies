package services.movies

import models.TmdbId
import java.time.Clock

import scala.concurrent.duration.*

import play.api.Logging
import services.evidence.LatestTitleYear
import tools.StampedRows

/**
 * Deletes the per-film enrichment state of films the corpus no longer holds.
 *
 * `freshness`, `enrichment_attempts` and `rating_cadence` keep one row per (source, film), keyed
 * `<source>|tmdb:<id>` — and nothing deleted one when its film left the corpus: every film the country
 * ever screened kept its rating stamps, last attempts and cadence for good.
 *
 * A sweep deletes a row when ALL of these hold:
 *  - its key is a film's TMDB key (`<source>|tmdb:<id>`): the title-keyed rows (a film with no tmdbId,
 *    the venue detail stamps) carry no identity this sweep can check, and are left;
 *  - no film of the corpus carries that tmdbId — read from a COMPLETE corpus scan (`liveTmdbIds`
 *    answers `None` for an incomplete one, and nothing is deleted);
 *  - it was last written longer ago than `keepFor`, so a film that drops out for a week and comes back
 *    keeps its cadence, and a film resolved during the sweep is not raced;
 *  - it still carries the stamp the scan read when it is deleted.
 *
 * Every store is scanned before the corpus is read, and the corpus before anything is deleted: a film
 * present at any moment of the corpus read protects its rows, and a scan that fails deletes nothing.
 *
 * Why this is a sweep and not an action on a film's removal (`MovieCache.retireProjected`, a change-stream
 * delete), as the unscreened and stranded-side-row cleanups are: at the moment a film leaves, its rows are
 * as fresh as its last rating refresh, so `keepFor` forbids deleting any of them — they come due `keepFor`
 * after their last write, a moment no write or delete marks. And a removal is not yet a departure: a merge
 * retires its loser BEFORE the survivor that takes over the TMDB id can be written (the store's unique
 * `tmdbId` index orders the two), so "no film holds this id" is briefly true of a film that stays.
 */
final class OrphanFilmStateSweep(
  stores:      Seq[(String, StampedRows)],
  liveTmdbIds: LatestTitleYear => Option[Set[TmdbId]],
  clock:       Clock,
  keepFor:     FiniteDuration = OrphanFilmStateSweep.KeepFor
) extends Logging {
  import OrphanFilmStateSweep.*

  /** Rows deleted per store; `None` when the corpus read was incomplete (nothing deleted, and not a completed run). */
  def sweep(): Option[Map[String, Int]] = {
    val now     = clock.instant() // the sweep's one read of the clock: its cutoff and the year its scan reads under
    val cutoff  = now.minusMillis(keepFor.toMillis)
    val scanned = stores.map((name, rows) => (name, rows, rows.stampedBefore(cutoff)))
    val swept   = liveTmdbIds(LatestTitleYear.at(now)).map(live => scanned.map((name, rows, stamped) => name -> rows.deleteIfStill(orphaned(stamped, live))).toMap)
    swept.fold(logger.warn("orphan film-state sweep: the corpus read was incomplete — nothing deleted"))(deleted =>
      logger.info(s"orphan film-state sweep: ${deleted.toSeq.sortBy(_._1).map((n, c) => s"$n $c").mkString(", ")} " +
        s"deleted (TMDB-keyed rows of films gone from the corpus, unwritten for ${keepFor.toDays}d)"))
    swept
  }
}

object OrphanFilmStateSweep {
  /** How long a gone film's rows are kept since they were last written. */
  val KeepFor: FiniteDuration = 30.days
  /** How often the sweep runs. */
  val Interval: FiniteDuration = 24.hours

  private val TmdbKey = """^[a-z]+\|tmdb:(\d+)$""".r
  /** The film a row's key names by its TMDB id, if that is how it is keyed. */
  def tmdbIdOf(key: String): Option[TmdbId] = key match {
    // `(\d+)` is mandatory in `TmdbKey`, never null.
    case TmdbKey(id) => id.nn.toIntOption.map(TmdbId(_))
    case _           => None
  }

  /** Of a store's rows `stamped` before the cutoff, those keyed by the TMDB id of a film the corpus no longer holds
   *  (`live`: the tmdbIds it holds). */
  def orphaned(stamped: Seq[(String, java.time.Instant)], live: Set[TmdbId]): Seq[(String, java.time.Instant)] =
    stamped.filter((key, _) => tmdbIdOf(key).exists(id => !live(id)))

  /** The tmdbIds of every film the repository holds, or `None` when it could not be read whole — read
   *  from `movies` alone, the cheapest scan there is: a tmdbId is the row's own field, not a side row's. */
  def liveTmdbIds(repository: MovieRepositoryReader): LatestTitleYear => Option[Set[TmdbId]] = year => {
    given LatestTitleYear = year
    val ids      = Set.newBuilder[TmdbId]
    val complete = repository.foreachRecordWithoutShowtimes(_.record.tmdbId.foreach(ids += _))
    Option.when(complete.isComplete)(ids.result())
  }
}
