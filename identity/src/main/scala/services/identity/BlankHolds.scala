package services.identity

import models.{ListingKey, TmdbId}
import services.identity.measures.ResolverDecision

/** THE PROJECTION HOLDS ONLY THE BLANKING WRITES, PER CLUSTER (the owner, 2026-12-05, docs/design/resolver-answer-snapshot.md
 *  section 7): a worker that starts holds no settled take (`agreement.StandingTakes` keeps none across a restart), so a
 *  cluster whose take waits is served no film (R1) -- and the projection wrote that none over the film the site showed
 *  (prod UK 2026-12-04T06:54, build 85126cf5: 299 listings still published left on no film in one tick, back once their
 *  clusters settled). The read model is the memory: a take with no film of a cluster that has not settled since the
 *  worker started (`unsettled`) keeps each of its listings on the TMDB film the store shows it on (`shown`); a listing on
 *  none stays on none. Everything else is written as decided: new listings, other films, a cluster settled on none. So a
 *  listing changes at most once, from the film it showed straight to the settled take. */
object BlankHolds {

  /** The film the store shows a listing on: a TMDB film, or the fallback a cluster with none was taken as. */
  final case class Shown(film: Option[TmdbId], fallback: Option[ResolverDecision.Fallback])

  /** The film the store shows its listings on, read off the stored film's record: its TMDB id, else the fallback its
   *  links name as `FilmRecordDrafts.heldLinks` wrote them (IMDb, then Wikidata, then Filmweb); a record of neither, none. */
  def shownOn(tmdbId: Option[TmdbId], record: Option[models.MovieRecord]): Option[Shown] =
    tmdbId.map(id => Shown(Some(id), None)).orElse(record.flatMap { r =>
      def taken(source: String, id: Option[String]) = id.map(i => Shown(None, Some(ResolverDecision.Fallback(source, i, 1.0))))
      taken("imdb", r.imdbId.map(_.value)).orElse(taken("wikidata", r.wikidataId.map(_.value)))
        .orElse(taken("filmweb", r.filmwebUrl.flatMap(models.FilmwebPages.idOf).map(_.value.toString)))
    })

  /** [[held]] over the store: each listing's stored film (`previousAt`) read as [[shownOn]] its record (`stored`, by id). */
  def heldOverStore(decisions: Seq[ResolverDecision], unsettled: ResolverDecision => Boolean,
                    previousAt: ListingKey => Option[StoredFilmRef], stored: models.FilmId => Option[models.StoredMovieRecord]): Seq[ResolverDecision] =
    held(decisions, unsettled, previousAt(_).flatMap(ref => shownOn(ref.tmdbId, stored(ref.id).map(_.record))))

  /** `decisions` with each take of no film that `unsettled` holds split by the film `shown` its listings on: those on a
   *  film keep it, the rest stay as decided. Every other decision is the object it was. */
  def held(decisions: Seq[ResolverDecision], unsettled: ResolverDecision => Boolean,
           shown: ListingKey => Option[Shown]): Seq[ResolverDecision] =
    decisions.flatMap(d => if d.film.isDefined || d.fallback.isDefined || !unsettled(d) then Seq(d) else splitByShown(d, shown))

  private def splitByShown(d: ResolverDecision, shown: ListingKey => Option[Shown]): Seq[ResolverDecision] =
    d.members.groupBy(shown).toSeq.collect { case (film, members @ (first +: _)) => (first, film, members) }
      .sortBy(_._1)(using ListingKey.ordering).map {
      case (_, None, members)       => if members.size == d.members.size then d else d.copy(members = members)(d.trace)
      case (_, Some(film), members) => d.copy(members = members, film = film.film, fallback = film.fallback)(d.trace)
    }
}
