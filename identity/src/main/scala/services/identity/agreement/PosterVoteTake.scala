package services.identity.agreement

import models.TmdbId
import services.identity.measures.{PosterEvidence, ResolverDecision}
import services.identity.vocabulary.{Answer, Dependency}

/** The POSTER-VOTE take of a cluster the families agreed on no film for ([[AgreementTakes.PosterVoteTake]]): the one
 *  candidate its venue posters match within [[PosterEvidence.VoteBits]], none vetoing it — named by TMDB's record of it,
 *  where there is a TMDB (`tmdb`). */
private[agreement] final class PosterVoteTake(tmdb: AgreementEvidence.Tmdb) {
  /** The decision with the one candidate the venue posters match taken ([[PosterEvidence.vote]]), by their `distances`
   *  to the cluster's candidates, its record read as its take's rounds hold it (`held`, [[HeldLookups.Record]]). */
  def voted(decision: ResolverDecision, distances: Answer[Seq[Map[TmdbId, Option[Int]]]], held: HeldAnswers): Option[ResolverDecision] =
    distances.answered.flatMap(PosterEvidence.vote).map { case (film, bits) =>
      val record = Option.when(tmdb == AgreementEvidence.Tmdb.Present)(held(HeldLookups.Record(Dependency.Via.Tmdb, film))).flatMap(_.answered.flatten)
      val named  = record.fold(s"tmdb $film")(_.titled)
      AgreementTakes.taking(decision)(ResolverDecision.Basis.Poster,
        s"the venue's poster matches $named ($bits bits), no other candidate's within ${PosterEvidence.VoteBits}", film = Some(film))
    }
}
