package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, PosterEvidence}
import services.identity.vocabulary.{Answer, Dependency, Question}

/** The venue posters' reading of the stage's takes, decided in rounds over keys: the posters a listing ALONE leads to ask
 *  ([[postersOf]]) and the distances of a take's posters to a cluster's candidates ([[takeDistances]]). */
private[agreement] final class TakePosters(evidence: AgreementEvidence, candidates: AgreementCandidates) {

  /** The posters `listing` ALONE leads the stage to ask while they are not hashed, noted in `asked`: its venue poster,
   *  then those of the films its own searches find ([[AgreementPipeline.questionsOf]]), as `alone` holds them -- decided
   *  in rounds over its keys ([[TakePosters.distancesOver]]), the films its searches find read as the model's
   *  resolver reads them, over TMDB's lookups as keys ([[HeldLookups.knownIn]]). None of the films while a search is
   *  unanswered: the search is a question already, and the posters its answer leads to are asked once it is
   *  (ModelInputGate's askLedTo). */
  def postersOf(listing: Listing, asked: mutable.Set[Question], alone: AgreementSnapshot): Unit =
    asked ++= HeldAnswers.rounds(KeySource.read(evidence.over(alone))) { held =>
      TakePosters.distancesOver(held, evidence.hasTmdb, Seq(listing).filter(PosterEvidence.shows), also = None)(
        HeldLookups.knownIn(held)(tmdb => ClusterCandidates.filmsOf(evidence.nodesOf(Seq(listing), tmdb))).value.getOrElse(Nil))._2
    }._1

  /** Where a take reads its keys: the stage's shared ones, and the clusters' candidates ([[CorrectionKeySource.Candidates]]). */
  private lazy val takeKeys = new CorrectionKeySource(evidence, candidates)

  /** The nearest each of the `cluster`'s candidates (and `also`, the film the families agree on) comes to each of its
   *  venue posters ([[PosterReading.distances]]), decided in rounds over its keys as the apply's answers hold them
   *  ([[TakePosters.distancesOver]]): the posters, the cluster's candidates and TMDB's records of them. */
  def takeDistances(cluster: AgreementEvidence.Cluster, showing: Seq[Listing], also: Option[Int],
                    asked: mutable.Set[Question]): Answer[Seq[Map[Int, Option[Int]]]] = {
    val (distances, asking) = HeldAnswers.rounds(KeySource.read(takeKeys)) { held =>
      TakePosters.distancesOver(held, evidence.hasTmdb, showing, also)(held(CorrectionKeySource.Candidates(cluster)).films)
    }._1
    asked ++= asking
    distances
  }
}

private[agreement] object TakePosters {
  /** The nearest each of a cluster's `candidates` (read only where a venue poster is shown) and `also` come to each of the
   *  venue posters `showing` show ([[PosterReading.distances]]), over what `held` holds: the posters, the question memory's
   *  say on them, and TMDB's records of the candidates ([[HeldLookups.Record]], all held a round at once) -- a function of
   *  `held`, with the posters it asks. */
  def distancesOver(held: HeldAnswers, hasTmdb: Boolean, showing: Seq[Listing], also: Option[Int])(
      candidates: => Seq[Int]): (Answer[Seq[Map[Int, Option[Int]]]], Set[Question]) = {
    val asking = mutable.Set.empty[Question]
    val tmdb   = new HeldLookups(held, Dependency.Via.Tmdb, mutable.Map.empty)
    val records: Seq[Int] => Int => Option[services.identity.measures.Film] = films => {
      held.hold(films.map(HeldLookups.Record(Dependency.Via.Tmdb, _)))
      tmdb.record(_).answered.flatten
    }
    (new PosterReading(held).distances(hasTmdb, records)(showing, also, asking, candidates), asking.toSet)
  }
}
