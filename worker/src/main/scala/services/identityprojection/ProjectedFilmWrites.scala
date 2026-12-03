package services.identityprojection

import models.MovieRecord
import models.{CacheKey, FilmId}
import services.evidence.LatestTitleYear
import services.identity.*
import services.movies.{MovieCache, WriteOutcome}

/** The identity projection's writes of its planned films to the store ([[IdentityProjection]]): their order under the
 *  store's unique indexes, the independent ones side by side, a cycle broken by parking, retirements between. Logs under
 *  the projection's `logger`. */
private[services] final class ProjectedFilmWrites(cache: MovieCache, logger: play.api.Logger) {

  /** Write `films` and retire `retired`, in the order the store's unique `key` / `tmdbId` indexes
   *  allow: a film whose key or TMDB id another document still holds waits until the retirements
   *  and the other writes have freed it; a cycle between two kept films (each holding the other's
   *  key) is broken by parking one under a key and id of its own first. Returns the films not written as planned
   *  (declined, or parked without their TMDB id) — the next projection tries them again — and, of those, the ones the
   *  store holds parked, as it holds them.
   *
   *  The `independent` films — new ones whose key and TMDB id nothing else holds or takes — are
   *  written side by side first: no order among them, or with the rest, can decide anything, and
   *  one at a time a country's first projection waited on ~2,250 films' round-trips in a row (a US
   *  boot). The rest keep the plan's order. */
  def apply(films: Seq[ProjectedFilm], retired: Seq[FilmId], independent: Set[FilmId],
            patchable: ProjectedFilm => Option[MovieRecord])(using LatestTitleYear): (Set[FilmId], Seq[ProjectedFilm]) = {
    val (apart, ordered) = films.partition(f => independent(f.id))
    val unwritten = tools.BoundedParallel.map("identity-projection-writes", apart, ProjectionWrite.WriteConcurrency)(f => Option.unless(write(f, patchable))(f))
    val first = unwritten.flatten ++ attempt(ordered, patchable)
    retired.foreach(retire)
    val second = attempt(first, patchable)
    val parked = second.map(ProjectedFilmWrites.parkedAs).filter(f => cache.writeProjected(f.id, CacheKey.stored(f.title, f.key), f.record) == WriteOutcome.Written)
    val last = attempt(second, patchable)
    warnLeft(last, parked)
    val declined = last.map(_.id).toSet
    (declined, parked.filter(f => declined(f.id)))
  }

  /** Write `f`, as a patch of what `patchable` says it is one of, or whole: whether the store took it. */
  private def write(f: ProjectedFilm, patchable: ProjectedFilm => Option[MovieRecord])(using LatestTitleYear): Boolean = {
    val key     = CacheKey.stored(f.title, f.key)
    val patch   = patchable(f)
    val before  = patch.orElse(cache.get(key))
    val written = patch.fold(cache.writeProjected(f.id, key, f.record))(cache.patchProjected(f.id, key, _, f.record, f.touched)) == WriteOutcome.Written
    // A film the projection rewrote under its key re-asks the enrichments whose inputs the write changed (a cinema's
    // director, an original title: MergeRetrigger), as a merge does -- or a lookup asked before they came in keeps its
    // answer while a whole resolve, all of them there from the start, gives another (Verify scrape recording #23).
    if (written) before.foreach(cache.retriggerAfterEnrichment(key, _, f.record))
    written
  }

  /** The films of `fs` the store did not take. */
  private def attempt(fs: Seq[ProjectedFilm], patchable: ProjectedFilm => Option[MovieRecord])(using LatestTitleYear): Seq[ProjectedFilm] =
    fs.filterNot(write(_, patchable))

  /** Retire `id`, a refusal logged. */
  private def retire(id: FilmId): Unit = {
    val outcome = cache.retireProjected(id)
    if (outcome != WriteOutcome.Written) tools.LogFields.warn(logger.underlyingLogger, s"identity projection: retiring $id: $outcome",
      Seq("film" -> id.value, "outcome" -> outcome.toString))
  }

  /** The films `last` the projection could not write, said out loud (the next projection retries them). */
  private def warnLeft(last: Seq[ProjectedFilm], parked: Seq[ProjectedFilm]): Unit =
    if (last.nonEmpty) tools.LogFields.warn(logger.underlyingLogger, s"identity projection: ${last.size} film(s) not written " +
      s"(e.g. ${last.head.id} under ${last.head.key}); ${parked.size} parked; the next projection retries",
      Seq("declined" -> last.size, "parked" -> parked.size,
        "declined_films" -> last.take(ProjectionWrite.FilmsNamed).map(f => s"${f.id.value}=${f.key}").mkString(" ")))
}

private[services] object ProjectedFilmWrites {
  /** `f` parked under a key and an id of its own, without its TMDB id: out of the way of the film that wants its. */
  def parkedAs(f: ProjectedFilm): ProjectedFilm = f.copy(key = s"~${f.id.value}|", record = f.record.copy(tmdbId = None), touched = None)
}
