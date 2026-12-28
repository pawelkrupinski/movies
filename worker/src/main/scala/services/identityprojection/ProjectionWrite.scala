package services.identityprojection

import scala.util.Try
import scala.util.chaining.scalaUtilChainingOps

import models.MovieRecord
import models.{CacheKey, FilmId, LeanRecords, StoredMovieRecord}
import services.evidence.LatestTitleYear
import services.identity.*
import services.identity.measures.Resolution
import services.movies.MovieCache
import services.titles.TitleNormalizer

/** The WRITE stage of THE IDENTITY PROJECTION ([[IdentityProjection]]): the FilmId map extended, the films that changed
 *  completed by the drafter (their venue slots built in full at the projection's year, over the projection's index) and written, the ids no film
 *  carries retired, a film newly identified announced, and the write logged. Logs under the projection's `logger`. */
final class ProjectionWrite(cache: MovieCache, filmIds: FilmIdCounterStore, announce: (CacheKey, MovieRecord) => Unit,
                            normalizer: TitleNormalizer, drafter: ProjectionDrafter, agreementBacklog: () => Boolean,
                            logger: play.api.Logger) {
  private val writes = new ProjectedFilmWrites(cache, logger)

  /** The films the last write could not write as planned, and of those the films the store holds parked, as it holds them. */
  private val lastUnwritten = new java.util.concurrent.atomic.AtomicReference((Set.empty[FilmId], Seq.empty[ProjectedFilm]))

  /** The films of the last write that were written as planned, of `changed` its changed ones, and the films the store
   *  holds parked: what the index holds as written. */
  def written(changed: Seq[ProjectedFilm]): Seq[ProjectedFilm] = {
    val (unwritten, parked) = lastUnwritten.get
    changed.filterNot(f => unwritten(f.id)) ++ parked
  }

  /** `run`'s films `drafted`, timed in its `phases`, from the scope `scoped`, written; `films`: how many the corpus holds once they are, and
   *  `resolution` the one they were drafted from, both for its tick and log line. */
  def apply(run: ProjectionRun, phases: ProjectionPhases, resolution: Resolution, scoped: ProjectionScoping.Scoped, drafted: ProjectionDrafter.Drafted, films: Int): ProjectionTick = {
    import drafted.{plan, scope}
    import run.{at, stored}
    given LatestTitleYear = LatestTitleYear.at(at) // the projection's one year: the instant it was made at
    val before    = stored.map(r => r.id -> r).toMap
    val planned   = ProjectionWrite.wholeWhereUnsafe(plan.films, scoped.movedElsewhere,
      if cache.holdsSlotsLean then ProjectionWrite.StoredSlots.Lean else ProjectionWrite.StoredSlots.InRecord)
    // The map first: a film written under a fresh id must be numbered before anything can see it.
    val _ = filmIds.insert(plan.counterAdditions) // none added: nothing written
    val moved = ProjectionWrite.movedFrom(before, normalizer)
    // Compared again once complete: a venue whose lean slot differs from the stored one is built in full from its rows,
    // and a film whose built slots are the ones stored moved nothing. Written, every hourly projection rewrote it as it
    // was and counted it as drift — "(key)", nothing of it named — where a scoped one left it (prod PL, 2026-10-27).
    val (changed, unmoved) = phases("compare")(planned.filter(moved)
      .pipe(films => drafter.complete(drafted.detailed, films, id => before.get(id).map(_.record), scoped.index, at)).partition(moved))
    warnUnbuilt(unmoved, planned)
    val (unwritten, parked) = phases("writes")(writes(changed, plan.retired, ProjectionWrite.independent(changed, plan.films, stored, normalizer),
      ProjectionWrite.patchSource(before, normalizer, scope), id => before.get(id).map(s => s.cacheKey(normalizer) -> s.record), at))
    val declined  = unwritten.size
    ProjectionWrite.identified(changed, before).foreach(announced)
    lastUnwritten.set((unwritten, parked))
    val tick = ProjectionTick(Some(resolution), Some(plan), run.listed, changed.size - declined, plan.retired.size, declined, None, phases.all,
      scoped = false, changed = changed,
      agreement = if agreementBacklog() then ProjectionTick.Agreement.Backlog else ProjectionTick.Agreement.Read)
    logWritten(tick, drafted, films, phases, unwritten)
    tick
  }

  /** Films drafted from venue slots a build from their rows does not give, left as stored: logged with what the venue
   *  slot memo held for each (its lean slot) and what it missed. */
  private def warnUnbuilt(unmoved: Seq[ProjectedFilm], drafted: Seq[ProjectedFilm]): Unit = if unmoved.nonEmpty then {
    val leanOf = drafted.iterator.map(f => f.id -> f.record).toMap
    logger.warn(s"identity projection: ${unmoved.size} film(s) drafted from venue slots a build from their rows does not give, " +
      s"left as stored: ${unmoved.sortBy(_.id.value).take(ProjectionWrite.FilmsNamed).map(f =>
        s"${f.id} (${ProjectionWrite.rebuilt(leanOf(f.id), f.record)})").mkString(", ")}")
  }

  /** `film`, newly identified, announced to the enrichment chain: a failure is logged, never thrown. */
  private def announced(film: ProjectedFilm): Unit =
    Try(announce(CacheKey.stored(film.title, film.key), film.record)).failed.foreach(e =>
      logger.error(s"identity projection: announcing ${film.id} (${film.title}) failed", e))

  /** The written projection's log line, with its fields: which films, a handful, what a retire or decline burst is
   *  drilled into by. */
  private def logWritten(tick: ProjectionTick, drafted: ProjectionDrafter.Drafted, films: Int, phases: ProjectionPhases,
                         unwritten: Set[FilmId]): Unit = {
    import drafted.{plan, scope}
    val seconds = phases.seconds
    tools.LogFields.logInfo(logger.underlyingLogger, f"identity projection: ${tick.listings} listings → $films films; wrote ${tick.written}, retired ${tick.retired}, " +
        s"declined ${tick.declined}; ${plan.regroupings}" +
        f" in $seconds%.1fs (${phases.render})",
      Seq("listings" -> tick.listings, "films" -> films, "written" -> tick.written, "retired" -> tick.retired, "declined" -> tick.declined,
        "seconds" -> math.round(seconds * 10) / 10.0, "scoped" -> !scope.whole,
        "retired_films" -> Option.when(plan.retired.nonEmpty)(plan.retired.take(ProjectionWrite.FilmsNamed).map(_.value).mkString(" ")),
        "declined_films" -> Option.when(unwritten.nonEmpty)(unwritten.take(ProjectionWrite.FilmsNamed).map(_.value).mkString(" "))))
  }
}

private[services] object ProjectionWrite {
  /** How the store holds a venue's slots: lean (without showtimes) or with the showtimes in the record. */
  enum StoredSlots derives CanEqual { case Lean, InRecord }

  /** How many films a projection's summary and warnings name, of those it retired or could not write. */
  val FilmsNamed = 50

  /** How many independent films a projection writes at once. */
  val WriteConcurrency = 8

  /** The films of the plan as they are compared: a film another writer moved since this projection last wrote it
   *  (`movedElsewhere`) may differ anywhere, so it is compared and written whole -- as is every film of a store holding
   *  showtimes in the record (`InRecord`): an untouched slot drafted lean is not the one it holds. */
  def wholeWhereUnsafe(films: Seq[ProjectedFilm], movedElsewhere: Set[FilmId], slots: StoredSlots): Seq[ProjectedFilm] =
    films.map(f => if f.touched.isDefined && (movedElsewhere(f.id) || slots == StoredSlots.InRecord) then f.copy(touched = None) else f)

  /** Whether a film differs from the stored one: under another key, or in what it holds (a lean film only where it touched). */
  def movedFrom(before: Map[FilmId, StoredMovieRecord], normalizer: TitleNormalizer): ProjectedFilm => Boolean =
    f => before.get(f.id).forall(s => s.key(normalizer) != f.key ||
      !f.touched.fold(LeanRecords.equal(f.record, s.record))(LeanRecords.equalAt(f.record, s.record, _)))

  /** What a film is written as a patch of: a projection of a scope (not the whole corpus) writes a film it keeps under its key as only what
   *  moved; a projection of the whole corpus writes every changed film whole -- the hourly rewrite that puts right anything
   *  a patch could not see. */
  def patchSource(before: Map[FilmId, StoredMovieRecord], normalizer: TitleNormalizer, scope: ProjectionScope): ProjectedFilm => Option[MovieRecord] =
    if scope.whole then _ => None else f => before.get(f.id).filter(s => s.key(normalizer) == f.key).map(_.record)

  /** The films of `changed` now identified otherwise -- by TMDB, or, one TMDB has no record of, by the fallback source's
   *  IMDb id -- once their TMDB answer is whole: announced while their details were still to come (TMDB failing), their
   *  IMDb-id recovery searched without the film's original title or director and was never asked again once they arrived. */
  def identified(changed: Seq[ProjectedFilm], before: Map[FilmId, StoredMovieRecord]): Seq[ProjectedFilm] =
    changed.filter(f => !awaitsDetails(f.record) && before.get(f.id).forall(s =>
      awaitsDetails(s.record) || s.record.tmdbId != f.record.tmdbId || s.record.imdbId != f.record.imdbId))

  /** Whether `record` names a TMDB film whose details — its cross-reference ids among them — TMDB has not given yet. */
  def awaitsDetails(record: MovieRecord): Boolean = record.tmdbDetailsOwed.isDefined

  /** The venue slots of `lean`, a film as drafted, that a build from their rows gave otherwise (`built`), each with the
   *  fields it differs in — `showtimes` for their digest — the first few named: the input a slot's memo key misses. */
  def rebuilt(lean: MovieRecord, built: MovieRecord): String = {
    val slots = lean.data.toSeq.flatMap { case (source, was) =>
      built.data.get(source).filterNot(LeanRecords.slotsEqual(was, _)).map { now =>
        val fields = ProjectionDrift.differing(was, now, Set("showtimes", "showtimesDigest", "showtimeStartMinutes")) ++ Option.when(models.ShowtimesDigest.slotDigest(was) != models.ShowtimesDigest.slotDigest(now))("showtimes")
        s"$source: ${fields.mkString(" ")}"
      }
    }.sorted
    (slots.take(3) ++ Option.when(slots.size > 3)(s"+${slots.size - 3} slots")).mkString("; ")
  }

  /** The films of `changed` whose write no other write can stand in the way of, nor be stood in the way
   *  of by: new to the store, under a key and a TMDB id no stored film holds and no other planned film
   *  takes. Written in any order, they land exactly as in the plan's. */
  def independent(changed: Seq[ProjectedFilm], planned: Seq[ProjectedFilm], stored: Seq[StoredMovieRecord],
                  normalizer: TitleNormalizer): Set[FilmId] = {
    val storedIds  = stored.map(_.id).toSet
    val heldKeys   = stored.map(_.key(normalizer)).toSet
    val heldTmdb   = stored.flatMap(_.record.tmdbId).toSet
    val keyTakers  = planned.groupMapReduce(_.key)(_ => 1)(_ + _)
    val tmdbTakers = planned.flatMap(_.record.tmdbId).groupMapReduce(identity)(_ => 1)(_ + _)
    changed.filter(f => !storedIds(f.id) && !heldKeys(f.key) && keyTakers(f.key) == 1 &&
      f.record.tmdbId.forall(id => !heldTmdb(id) && tmdbTakers(id) == 1)).map(_.id).toSet
  }
}
