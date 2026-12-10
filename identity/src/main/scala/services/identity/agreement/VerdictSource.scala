package services.identity.agreement

import scala.collection.mutable

import services.identity.IdentityLookups
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Dependency, Memo, Question, VoterFamily}

/** Where the cluster `id` (its `listings`, digesting to `digest`) is read from as its verdict is decided in rounds
 *  ([[VerdictKey]]): the stage's `evidence`, the verdict index, the `inline` asks, the cluster's own
 *  waits (`clusters`), and the verdict `found` for it, in the apply `pass`. Each reading is made once, by the
 *  orchestrator ([[ClusterVerdicts.verdictOf]]). */
private[agreement] final class VerdictSource(evidence: AgreementEvidence, verdicts: VerdictIndex, inline: InlineAsker,
                                             clusters: ClusterVerdicts, id: String, listings: Seq[Listing], digest: Long,
                                             found: Option[StoredVerdict], pass: AgreementPass) extends KeySource with InlineAsker.Source {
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
  def givenUpOn(gaps: Set[Question]): Boolean = gaps.forall(evidence.givenUpOn)
  def wasAttempted(question: Question): Boolean = evidence.attempted(question)
  def wasTried(question: Question): Boolean     = evidence.tried(question)
  def newShape: Boolean                      = clusters.newCluster(digest)
  def year: Option[Long]                     = evidence.readNow(Dependency.Year)

  /** `family`'s verdict on the listings, with the gaps it met and what it read ([[AgreementEvidence.familyVerdict]]). */
  def verdict(family: VoterFamily): Noted[Answer[FamilyVerdict]] = evidence.notedVerdict(listings, family)

  /** A cluster with a newly scraped listing: its families asked now, inline, so its first take reads their answers —
   *  and the questions those answers lead to (a search's hits' records), a round each, asking only what no round
   *  before did, all within the one bound ([[InlineAsker.asking]]: the round `count`, asking `next`; whether it was
   *  made). Else such a question waited on the queue, and the take came at a later apply none of its own inputs moved
   *  at, another cluster's ask having filed it (UK Rio's "Rocky Horror", convergence #2473: the record of a hit
   *  Metacritic's search found). The shape noted as asked, with what the first round asks, as it is made. */
  def askedInline(count: Int, next: Set[Question]): Boolean = asking.askedInline(count, next)
  private lazy val asking = inline.asking { first => inline.asked += digest; pass.inline(id) = (pass.startedAt, first) }

  /** The evidence nodes the model's resolver reads of the listings through TMDB, as a fill weighs them
   *  ([[HeldLookups.knownRead]]): decided in rounds over TMDB's answers, each read once, with the receipt they noted. */
  def nodes: Noted[Option[Seq[services.identity.IdentityResolver.NodeEvidence]]] =
    HeldLookups.knownRead(this)(evidence.nodesOf(listings, _))

  /** A round of the verdict's keys read, their answers in the keys' order ([[KeySource.read]]). */
  def read(keys: Seq[HeldAnswers.SourcedKey[?, VerdictSource]]): Seq[Any] = KeySource.read(this)(keys)

  def answers: AgreementSnapshot    = evidence.answers
  def venues: IdentityLookups       = evidence.venues
  def tmdbReads: TmdbReadTracking   = evidence.tmdbReads
}

private[agreement] object VerdictSource {
  /** `listings` with what their venues' pages state ([[AgreementEvidence.statedBy]]), as `held` holds them: the pages'
   *  presence, then the pages, a round each -- read of the venues' lookups, in no receipt. */
  def statedIn(held: HeldAnswers, listings: Seq[Listing]): Seq[Listing] = {
    import HeldLookups.{HasPage, Page}
    val venues = Dependency.Via.Venues
    held.hold(listings.map(HasPage(venues, _)))
    held.hold(listings.filter(listing => held(HasPage(venues, listing))).map(Page(venues, _)))
    listings.map(listing => AgreementEvidence.statedBy(listing, Option.when(held(HasPage(venues, listing)))(held(Page(venues, listing)))))
  }

  /** TMDB's own vote on the no-match `decision` ([[HeldLookups.voteOn]]), its record read through TMDB's lookups as `held`
   *  holds them (`tmdb`), else the venues' (which know no film), as the verdict's receipt notes it. */
  def voted(held: HeldAnswers, decision: ResolverDecision, tmdb: AgreementEvidence.Tmdb): Noted[Option[SourceRecord]] = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val vote    = new HeldLookups(held, if (tmdb == AgreementEvidence.Tmdb.Present) Dependency.Via.Tmdb else Dependency.Via.Venues, receipt).voteOn(decision)
    Noted(vote, reads = receipt.toMap)
  }

}
