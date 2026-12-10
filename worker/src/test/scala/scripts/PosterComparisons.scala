package scripts

import models.{ImdbId, TmdbId}
import services.identity.IdentityResolver.NodeEvidence
import services.identity.agreement.FamilyVerdict
import services.identity.measures.{FallbackIds, Listing, PosterEvidence}
import services.identity.vocabulary.PosterHash

/** The poster comparisons the agreement stage makes for a cluster, made again by the programs that measure its evidence. */
object PosterComparisons {
  /** The TMDB films the cluster's evidence reaches: its nodes' candidates neither denied nor an edition apart from a listing of
   *  `showing`, then those its family verdicts name, an IMDb id found on TMDB by `found`. */
  def filmsReached(nodes: Seq[NodeEvidence], verdicts: Seq[FamilyVerdict], showing: Seq[Listing])(found: ImdbId => Option[TmdbId]): Seq[TmdbId] = {
    val scored = nodes.flatMap(_.candidates).filterNot(candidate => candidate.denied || FallbackIds.isFallback(candidate.tmdbId) ||
      showing.exists(PosterEvidence.editionsApart(_, candidate.film))).map(_.tmdbId)
    val named  = verdicts.flatMap(verdict => verdict.pick.map(_.record) ++ verdict.leaning).flatMap(record => record.tmdb.orElse(record.imdb.flatMap(found)))
    (scored ++ named).distinct
  }

  /** Each of the `shown` posters' nearest distance to each of `films`, by the posters `held` of it. */
  def distances(shown: Seq[PosterHash], films: Seq[TmdbId])(held: TmdbId => Seq[PosterHash]): Seq[Map[TmdbId, Option[Int]]] = {
    val hashes = films.sorted.map(film => film -> held(film))
    shown.map(poster => hashes.map { case (film, posters) => film -> PosterEvidence.nearest(Seq(poster), posters) }.toMap)
  }
}
