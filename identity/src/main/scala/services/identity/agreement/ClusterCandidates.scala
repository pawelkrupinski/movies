package services.identity.agreement

import models.TmdbId
import services.identity.measures.{FallbackIds, Listing}
import services.identity.vocabulary.{Dependency, Memo}

/** Each cluster's TMDB candidates, none denied, at its listings' digest: what its posters are compared against, a relay
 *  joined over, a correction matches a family's pick to — read through `evidence` ([[AgreementEvidence]]), and kept
 *  while what they read stands (`changes`: the answers filed since a version). */
private[agreement] final class ClusterCandidates(evidence: AgreementEvidence, changes: AnswerChanges) {
  import ClusterCandidates.CandidateFilms

  /** A cache of the TMDB answers each cluster's read took ([[Memo]]): kept while none of them was filed since. */
  private[agreement] val candidateFilms = new Memo[String, CandidateFilms](_.reads, _ => false)

  /** An apply's pass begins: the candidates' filings met in the last one forgotten ([[Memo.newPass]]). */
  def newPass(): Unit = candidateFilms.newPass()
  /** Forget the candidates of every cluster but those `seen`. */
  def forgetAllBut(seen: collection.Set[String]): Unit = (candidateFilms.keys.toSet -- seen).foreach(candidateFilms.remove)

  /** The TMDB films the cluster `id`'s own evidence reaches, none denied — a cache of its listings and of every TMDB
   *  answer the read took (its receipt): kept while its listings' `digest` stands and none of those answers filed since
   *  moved (a filing re-read and compared by value, [[Memo.clean]]); none, read again once something is filed (another
   *  `version`), while a TMDB question of theirs has no answer. Read afresh, they are decided in rounds over TMDB's
   *  lookups as keys ([[HeldLookups.knownRead]], read of the apply's answers), each read once; kept, what they read is
   *  tracked among the apply's reads as reading it afresh tracks it. With what they read: what a decision reading them
   *  notes in its receipt ([[CorrectionRecords.candidatesOf]]). */
  def read(id: String, digest: Long, listings: Seq[Listing]): CandidateFilms = {
    val applying = evidence.version
    val kept = candidateFilms.get(id).filter(kept => kept.digest == digest && kept.blindAt.forall(_ == applying) &&
      candidateFilms.clean(id, digest, applying, changes.changedSince, again = (read, recorded) => evidence.digestNow(read, AgreementEvidence.listingIn(listings)).contains(recorded)))
    kept.foreach(now => evidence.tracked(now.reads))
    kept.getOrElse {
      // read blind — a search with no answer — it is kept only while nothing is filed: the digest does not move when TMDB
      // answers, so kept for good, "none" stood for good; kept for no pass, every pass searched live TMDB again
      val fresh = if (!evidence.hasTmdb) CandidateFilms(digest, Nil, None, Map.empty) else {
        val read = HeldLookups.knownRead(evidence)(tmdb => ClusterCandidates.filmsOf(evidence.nodesOf(listings, tmdb)))
        CandidateFilms(digest, read.value.getOrElse(Nil), Option.when(read.value.isEmpty)(applying), read.reads)
      }
      candidateFilms.put(id, fresh); candidateFilms.check(id, digest, applying)
      fresh
    }
  }
}

private[agreement] object ClusterCandidates {
  /** A cluster's candidates read at its listings' `digest` — `blindAt` the version they were read at while a TMDB search
   *  had no answer, to be read again at another — with what the read took (its receipt). */
  final case class CandidateFilms(digest: Long, films: Seq[TmdbId], blindAt: Option[Long], reads: Map[Dependency, Long])

  /** The TMDB films evidence `nodes` reach: their candidates, none denied and no fallback id, in id order. */
  def filmsOf(nodes: Seq[services.identity.IdentityResolver.NodeEvidence]): Seq[TmdbId] =
    nodes.flatMap(_.candidates.filterNot(_.denied).map(_.tmdbId)).filterNot(FallbackIds.isFallback).distinct.sorted
}
