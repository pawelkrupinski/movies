package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, Question, VoterFamily}

/** Where a model take's correction's reading reads its keys ([[CorrectionReading.correctionOf]]): the stage's shared
 *  ones, of `evidence` ([[KeySource]]), the cluster's candidates ([[CorrectionKeySource.Candidates]]), of `candidates`'
 *  ([[ClusterCandidates]]), and the families' verdicts on its listings ([[CorrectionKeySource.Verdict]]). The take's own
 *  keys besides are read of its [[CorrectionSource]]. */
private[agreement] open class CorrectionKeySource(evidence: AgreementEvidence, candidates: AgreementCandidates) extends KeySource {
  def answers: AgreementSnapshot  = evidence.answers
  def venues: IdentityLookups     = evidence.venues
  def tmdbReads: TmdbReadTracking = evidence.tmdbReads
  def wasAttempted(question: Question): Boolean = evidence.attempted(question)
  def wasTried(question: Question): Boolean     = evidence.tried(question)
  /** The families, in their order, as the apply holds them: whose verdicts a reading reads. */
  def families: Seq[VoterFamily] = evidence.families
  /** The TMDB films `cluster`'s own evidence reaches ([[ClusterCandidates.read]]). */
  def candidatesOf(cluster: AgreementEvidence.Cluster): ClusterCandidates.CandidateFilms = candidates.clusters.read(cluster.id, cluster.digest, cluster.listings)
  /** `family`'s verdict on `listings` ([[AgreementEvidence.notedVerdict]]). */
  def verdict(listings: Seq[Listing], family: VoterFamily): Noted[Answer[FamilyVerdict]] = evidence.notedVerdict(listings, family)
}

private[agreement] object CorrectionKeySource {
  /** The TMDB films the `cluster`'s own evidence reaches, kept or read afresh ([[ClusterCandidates.read]]): a memo of
   *  the stage, read by the reading's orchestrator. */
  final case class Candidates(cluster: AgreementEvidence.Cluster) extends HeldAnswers.SourcedKey[ClusterCandidates.CandidateFilms, CorrectionKeySource] {
    def readIn(source: CorrectionKeySource): ClusterCandidates.CandidateFilms = source.candidatesOf(cluster)
  }
  /** `family`'s verdict on `listings` ([[FamilyVerdicts.verdict]]), with the gaps it met and what it read: kept while what
   *  its resolve read reads alike, else resolved again -- the orchestrator's reading, read of the families a round at once,
   *  and again after each round of an inline ask. */
  final case class Verdict(listings: Seq[Listing], family: VoterFamily) extends HeldAnswers.AskedAgain[Noted[Answer[FamilyVerdict]], CorrectionKeySource] {
    // a reading reads one cluster's listings: held by their keys, hashed once
    override val hashCode: Int = (listings.map(_.key), family).##
    def readIn(source: CorrectionKeySource): Noted[Answer[FamilyVerdict]] = source.verdict(listings, family)
  }
}
