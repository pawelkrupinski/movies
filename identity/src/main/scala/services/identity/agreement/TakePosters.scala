package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Listing, PosterEvidence}
import services.identity.vocabulary.{Answer, Question}

/** The venue posters' reading of the stage's takes, decided in rounds over keys: the posters a listing ALONE leads to ask
 *  ([[postersOf]]), and a take's rounds with its posters' distances to the cluster's candidates ([[takeRounds]]). */
private[agreement] final class TakePosters(evidence: AgreementEvidence, candidates: AgreementCandidates) {

  /** The posters `listing` ALONE leads the stage to ask while they are not hashed, noted in `asked`: its venue poster,
   *  then those of the films its own searches find ([[AgreementPipeline.questionsOf]]), as `alone` holds them -- decided
   *  in rounds over its keys ([[PosterReading.distancesOver]]), the films its searches find read as the model's
   *  resolver reads them, over TMDB's lookups as keys ([[HeldLookups.knownIn]]). None of the films while a search is
   *  unanswered: the search is a question already, and the posters its answer leads to are asked once it is
   *  (ModelInputGate's askLedTo). */
  def postersOf(listing: Listing, asked: mutable.Set[Question], alone: AgreementSnapshot): Unit =
    asked ++= HeldAnswers.rounds(KeySource.read(evidence.over(alone))) { held =>
      PosterReading.distancesOver(held, evidence.hasTmdb, Seq(listing).filter(PosterEvidence.shows), also = None)(
        HeldLookups.knownIn(held)(tmdb => ClusterCandidates.filmsOf(evidence.nodesOf(Seq(listing), tmdb))).value.getOrElse(Nil))._2
    }._1

  /** Where a take reads its keys: the stage's shared ones, and the clusters' candidates ([[CorrectionKeySource.Candidates]]). */
  private lazy val takeKeys = new CorrectionKeySource(evidence, candidates)

  /** What `decide` comes to for a take of `cluster`, decided in rounds over its keys as the apply's answers hold them
   *  ([[HeldAnswers.rounds]]): given what it holds and the nearest each of the cluster's candidates (and the film given,
   *  `also`) comes to each of its venue posters (those `showing` show), over the same keys -- the posters, the cluster's
   *  candidates and TMDB's records of them ([[PosterReading.distancesOver]]) -- the posters they ask noted in the set
   *  given. A function of what it reads: each key read once, however many rounds the take takes. */
  def takeRounds[R](cluster: AgreementEvidence.Cluster, showing: Seq[Listing])(
      decide: (HeldAnswers, (Option[Int], mutable.Set[Question]) => Answer[Seq[Map[Int, Option[Int]]]]) => R): R =
    HeldAnswers.rounds(KeySource.read(takeKeys)) { held =>
      decide(held, (also, asked) => {
        val (distances, asking) = PosterReading.distancesOver(held, evidence.hasTmdb, showing, also)(held(CorrectionKeySource.Candidates(cluster)).films)
        asked ++= asking
        distances
      })
    }._1
}

