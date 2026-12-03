package services.identity.agreement

import services.identity.IdentityLookups

/** Where a model take's correction's reading reads its keys ([[CorrectionReading.read]]): the stage's shared ones, of
 *  `evidence` ([[KeySource]]), and the cluster's candidates ([[CorrectionKeySource.Candidates]]), of `candidates`' ([[ClusterCandidates]]). */
private[agreement] final class CorrectionKeySource(evidence: AgreementEvidence, candidates: AgreementCandidates) extends KeySource {
  def answers: AgreementSnapshot  = evidence.answers
  def venues: IdentityLookups     = evidence.venues
  def tmdbReads: TmdbReadTracking = evidence.tmdbReads
  /** The TMDB films `cluster`'s own evidence reaches ([[ClusterCandidates.read]]). */
  def candidatesOf(cluster: AgreementEvidence.Cluster): ClusterCandidates.CandidateFilms = candidates.clusters.read(cluster.id, cluster.digest, cluster.listings)
}

private[agreement] object CorrectionKeySource {
  /** The TMDB films the `cluster`'s own evidence reaches, kept or read afresh ([[ClusterCandidates.read]]): a memo of
   *  the stage, read by the reading's orchestrator. */
  final case class Candidates(cluster: AgreementEvidence.Cluster) extends HeldAnswers.SourcedKey[ClusterCandidates.CandidateFilms, CorrectionKeySource] {
    def readIn(source: CorrectionKeySource): ClusterCandidates.CandidateFilms = source.candidatesOf(cluster)
  }
}
