package services.tasks

import tools.LibraryEquality.given

import java.time.{Clock, Instant, LocalDate}

import scala.concurrent.duration.*
import scala.util.Try

import models.{Country, FreshnessKind, TmdbId}
import play.api.Logging
import services.cadence.{RatingCadence, RatingCadenceStore}
import services.evidence.LatestTitleYear
import services.movies.MovieCacheReader

/** Each film's release date (TMDB's primary one), as far as the worker knows it. */
trait ReleaseDates {
  /** The release dates of those of `tmdbIds` that have one. */
  def releasedOn(tmdbIds: Seq[TmdbId]): Map[TmdbId, LocalDate]
}

/**
 * How long each rating key (`<site>|tmdb:<id>`) of a film near its release may wait at most -- the cap
 * [[RatingSchedule]] puts on its adaptive cadence ([[RatingCadence.premiereCap]]): every source the country refreshes
 * and the row is eligible for, rated or not.
 *
 * Without it a film's rating cadence backs off before release exactly as a settled film's does: nothing changes, so by
 * its premiere it sat at 16h-4 days, and the first rating landed up to ~1.5 days after the site had one ("Jak żyć, żeby
 * nie zwariować", fw|tmdb:1489938, 32h on the eve of its 2026-10-23 release). Holding only the still-unrated sources was
 * not enough: a first score drops the backoff one level, and the source left the watch with it, so "Avengers: Doomsday"'s
 * first RT score, 51% on its 2026-12-16 release day, stood for 64h while RT fell to 44% (the owner, 2026-12-17). The
 * scores move most in exactly those weeks, so every source of the film is held through them.
 *
 * The due schedule asks this for every (film, source) on every reaper tick and handler pickup,
 * so the answer is a map rebuilt at most every [[PremiereRatingWatch.RebuildEvery]] from the
 * cache, with each film's release date read once a day. A rebuild that fails keeps the last
 * map: the cap only ever makes a film refresh sooner.
 */
final class PremiereRatingWatch(
  cache:        MovieCacheReader,
  releases:     ReleaseDates,
  country:      Country,
  clock:        Clock,
  rebuildEvery: FiniteDuration = PremiereRatingWatch.RebuildEvery
) extends Logging {
  private val sources = RatingSources.forCountry(country)

  // The caps as last built and when: one caller rebuilds them once stale, the others answered from them meanwhile.
  private val held = new tools.concurrent.ExpiringSnapshot[(Instant, Map[String, FiniteDuration])]
  // Release dates by film, `None` for a film with none; dropped whole once a day so a corrected date is taken up.
  // Read and replaced by the one rebuild running.
  private val datedRef = new java.util.concurrent.atomic.AtomicReference[(LocalDate, Map[TmdbId, Option[LocalDate]])]((LocalDate.MIN, Map.empty))

  /** The longest `dedupKey` may wait, while its film is near its release. */
  def capFor(dedupKey: String): Option[FiniteDuration] = current().get(dedupKey)

  private def current(): Map[String, FiniteDuration] = {
    val now = clock.instant()
    held.get(!_.exists { case (at, _) => now.isBefore(at.plusMillis(rebuildEvery.toMillis)) }) {
      // A rebuild that fails keeps the last map, as of now: the next is tried a full period later, not at every ask.
      val built = Try(build(now))
      built.failed.foreach(exception => logger.error(s"[${country.code}] premiere rating watch rebuild failed: ${exception.getMessage}"))
      val caps = built.getOrElse(held.peek.map(_._2).getOrElse(Map.empty))
      Some(now -> caps)
    }.fold(Map.empty[String, FiniteDuration])(_._2)
  }

  private def build(now: Instant): Map[String, FiniteDuration] = {
    given LatestTitleYear = LatestTitleYear.at(now) // the rebuild's one instant (CLAUDE.md, "Read once")
    val today    = now.atZone(country.zone).toLocalDate
    val eligible = cache.entries.flatMap { case (_, record) =>
      record.tmdbId.map(_ -> sources.filter(_.eligible(record)))
    }.filter(_._2.nonEmpty)
    val releaseOf = datesFor(eligible.map(_._1).distinct, today)
    PremiereRatingWatch.caps(eligible.map { case (id, ofFilm) => (id, ofFilm.map(_.kind), releaseOf.get(id).flatten) }, today)
  }

  private def datesFor(ids: Seq[TmdbId], today: LocalDate): Map[TmdbId, Option[LocalDate]] = {
    val dated   = datedRef.get
    val known   = if dated._1 == today then dated._2 else Map.empty[TmdbId, Option[LocalDate]]
    val missing = ids.filterNot(known.contains)
    val read    = if missing.isEmpty then Map.empty else releases.releasedOn(missing)
    val all     = known ++ missing.map(id => id -> read.get(id))
    datedRef.set((today, all))
    all
  }
}

object PremiereRatingWatch {
  /** How stale the map may be: a film entering or leaving its window is seen this late at most. */
  val RebuildEvery: FiniteDuration = 10.minutes

  /** Each rating key of the `films` (a film, the kinds of its eligible sources, its release date if known) near their
   *  release on `today`, with its cap ([[RatingCadence.premiereCap]]). */
  def caps(films: Seq[(TmdbId, Seq[FreshnessKind], Option[LocalDate])], today: LocalDate): Map[String, FiniteDuration] =
    films.iterator.flatMap { case (id, kinds, release) =>
      release.flatMap(RatingCadence.premiereCap(_, today)).iterator.flatMap(cap => kinds.map(_.tmdbKey(id) -> cap))
    }.toMap
}

/** The ONE due schedule every rating refresh shares — the reaper's enqueue gate and each
 *  [[RatingWork]]'s pickup gate (see [[DueWindow]]): each key's adaptive cadence
 *  ([[RatingCadence]]), capped by `premiereCap` while its film is near its release
 *  ([[PremiereRatingWatch]]). `cadence` is by-name: the worker builds this window eagerly,
 *  ahead of the store it reads at each call. */
object RatingSchedule {
  def dueWindow(cadence: => RatingCadenceStore, premiereCap: String => Option[FiniteDuration]): DueWindow =
    new DueWindow(key => RatingCadence.intervalNearPremiere(cadence.statsFor(key), premiereCap(key)), RatingCadence.BaseInterval)
}
