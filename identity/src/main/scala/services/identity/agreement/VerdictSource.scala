package services.identity.agreement

import scala.collection.mutable

import services.identity.IdentityLookups
import services.identity.measures.{IdentityMeasures, Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Dependency, Memo, Question}

/** Where the cluster `id` (its `listings`, digesting to `digest`) is read from as its verdict is decided in rounds
 *  ([[VerdictKey]]): the stage's `evidence`, the verdict index, the `takes`' fill, the `inline` asks, the cluster's own
 *  waits (`clusters`), and the verdict `found` for it, in the apply `pass`. Each reading is made once, by the
 *  orchestrator ([[ClusterVerdicts.verdictOf]]). */
private[agreement] final class VerdictSource(evidence: AgreementEvidence, verdicts: VerdictIndex, takes: AgreementTakes,
                                             inline: InlineAsker, clusters: ClusterVerdicts, decision: ResolverDecision, id: String,
                                             listings: Seq[Listing], digest: Long, found: Option[StoredVerdict], pass: AgreementPass) {
  private def now(read: Dependency): Option[Long] = evidence.digestNow(read, AgreementEvidence.listingIn(listings))

  def clean: ReceiptKeys.Cleaned = {
    // a filing of what it read is compared by value, that answer alone read again ([[Memo.clean]]'s `again`)
    var reread = false
    val clean  = verdicts.clean(id, digest, pass.version, again = { (read, recorded) => reread = true; now(read).contains(recorded) })
    ReceiptKeys.Cleaned(clean, reread)
  }
  def verified: Memo.Validation = found.fold(Memo.Validation.None)(verdicts.verified(id, _, now))
  def stands: Boolean           = found.exists(verdicts.stands(_, now))
  def stale: Set[Question]      = found.fold(Set.empty[Question])(_.reads.keys.flatMap(evidence.staleOf).toSet)
  def unreached: Set[Question]  = found.fold(Set.empty[Question])(clusters.unreached(_).toSet)

  def answered(gaps: Set[Question]): Boolean = gaps.forall(evidence.answered)
  def tried(gaps: Set[Question]): Boolean    = gaps.forall(evidence.tried)
  def newShape: Boolean                      = clusters.newCluster(digest)
  def year: Option[Long]                     = evidence.readNow(Dependency.Year)
  def stated: Seq[Listing]                   = listings.map(evidence.asStated)

  def families: Noted[Seq[Answer[FamilyVerdict]]] = {
    val gaps  = mutable.Set.empty[Question]
    val reads = mutable.Map.empty[Dependency, Long]
    val verdicts = evidence.verdictsOf(listings, gaps, reads)
    Noted(verdicts, gaps.toSet, reads.toMap)
  }

  /** A cluster with a newly scraped listing: its families asked now, inline, so its first take reads their answers —
   *  and the questions those answers lead to (a search's hits' records), a round each, asking only what no round
   *  before did, all within the one bound. Else such a question waited on the queue, and the take came at a later
   *  apply none of its own inputs moved at, another cluster's ask having filed it (UK Rio's "Rocky Horror",
   *  convergence #2473: the record of a hit Metacritic's search found). */
  def askedInline(first: Noted[Seq[Answer[FamilyVerdict]]]): Noted[Seq[Answer[FamilyVerdict]]] = {
    inline.asked += digest
    pass.inline(id) = (pass.startedAt, first.asked)
    inline.askedInline(first, first.asked)(() => families)(VerdictSource.stillAsking)
  }

  /** TMDB's own vote, read through TMDB as the verdict's receipt notes it: the venues' lookups answer venue pages alone,
   *  every film unknown (the worker's VenueDetailLookups). */
  def vote: Noted[Option[SourceRecord]] = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val vote    = evidence.receipting(receipt)(VerdictSource.voteOf(decision, evidence.looked.getOrElse(evidence.venuesLooked)))
    Noted(vote, reads = receipt.toMap)
  }

  def fill(known: Seq[FamilyVerdict], stated: Seq[Listing], year: Int): Noted[Answer[Option[StoredFill]]] = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val asked   = mutable.Set.empty[Question]
    val fill    = evidence.receipting(receipt)(takes.filledOf(decision, listings, known, stated, year, asked, receipt))
    Noted(fill, asked.toSet, receipt.toMap)
  }
}

private[agreement] object VerdictSource {
  /** What an inline ask's next round asks after reading `now`, given everything `asked` so far: the gaps left, while a
   *  family's verdict is one. */
  def stillAsking(now: Noted[Seq[Answer[FamilyVerdict]]], asked: Set[Question]): Set[Question] =
    if (now.value.contains(Answer.Unknown)) now.asked -- asked else Set.empty

  /** TMDB's own vote on a no-match: the film it leans to, else the best-ranked candidate it weighed — its record as
   *  `lookups` reads it (the verdict's receipt), so it links to a family's pick by facts as well as by ids. */
  def voteOf(decision: ResolverDecision, lookups: IdentityLookups): Option[SourceRecord] =
    decision.leaning.orElse(decision.candidate).map { vote =>
      val ids = SourceRecord.ofLeaning(vote)
      lookups.film(vote.film).answered.flatten.fold(ids)(film => SourceRecord(film,
        ids.crossIds ++ IdentityMeasures.imdbId(film.imdbNumber).map("imdb" -> _)))
    }
}
