package services.identity.agreement

import scala.collection.mutable

import models.ListingKey
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Dependency, Question}

/** Where the model take `decision` (its correction stored under `key`, over listings digesting to `digest`) is read
 *  from: the stage's `evidence`, the correction's `reading`, the verdict index and the `inline` asks, in the apply `pass`. */
private[agreement] final class CorrectionSource(evidence: AgreementEvidence, reading: CorrectionReading, verdicts: VerdictIndex,
                                                inline: InlineAsker, decision: ResolverDecision,
                                                listingOf: ListingKey => Option[Listing], key: String, digest: Long, pass: AgreementPass) {
  // the take's listings sorted only to be read: a stored correction is checked by `digest` alone
  private lazy val listings = AgreementEvidence.sortedListings(decision.members, listingOf)

  /** A TMDB lookup's filing read again and compared, as a verdict's is: when every TMDB search was filed under one id,
   *  any search filed anywhere reached every take that read one, and each was read afresh — 700 PL takes an apply, the
   *  budget never caught up (the drift replay timing out, run 1641); each search has its own filing since
   *  (docs/design/search-filing-ids.md). A family's answer, a poster or a question asked that was filed decides it
   *  again. */
  def clean: Boolean =
    verdicts.clean(key, digest, pass.version, again = CorrectionSource.lookupsOnly(evidence.digestNow(_, AgreementEvidence.listingIn(listings))))

  def tried(gaps: Set[Question]): Boolean                  = gaps.forall(evidence.tried)
  def unasked(waits: Option[Set[Question]]): Set[Question] = CorrectionSource.unasked(waits, evidence.tried)
  /** A model take's correction the stage meets in this SHAPE (`digest`, [[StoredCorrection.digestOf]]) for the first
   *  time since it started — none held of that shape under any key, none asked inline — past its first pass: what the
   *  stage asks the families of inline ([[InlineAsker]]), as it does a new cluster's. */
  def newShape: Boolean = inline.mayAsk(digest, verdicts.byListings(digest, correction = true).isDefined)

  /** Its receipt: every TMDB record and search, family answer and poster it read and every question it asked, so a
   *  filing of one reads it again ([[AgreementEvidence.receipting]]). */
  def read(): CorrectionKeys.Read = {
    val receipt = mutable.Map.empty[Dependency, Long]
    val read    = evidence.receipting(receipt)(reading.correctionOf(decision.film.get, AgreementEvidence.Cluster(key, listings, digest)))
    Noted(read, reads = receipt.toMap)
  }

  /** A take of a newly met shape — a listing joined it, a scrape reshaped it: the families its correction waits on
   *  asked now, inline, as a new cluster's are, so its first take reads their answers — else it was served as the model
   *  took it until they came in, and corrected after (PL "Ktoś całkiem obcy", 2026-10-25: 21 s on 2007's film). And the
   *  questions those answers lead to (a family's search's records), a round each, asking only what no round before
   *  did, all within the one bound -- as a new cluster's inline ask follows them ([[AgreementStage.InlineRounds]]). One
   *  round left them on the queue: UK Chichester's "The Ties That Bind Us" took 2008's film when its record was filed,
   *  its correction waiting on the wiki, IMDb, Rotten Tomatoes and Metacritic records the first round's searches
   *  named, and was corrected rounds later (drift slice, seed 3). */
  def askedInline(first: CorrectionKeys.Read, asking: Set[Question]): CorrectionKeys.Read = {
    inline.asked += digest
    pass.shapes += digest
    inline.askedInline(first, asking)(() => read())((now, asked) => unasked(now.value._2).filterNot(asked))
  }
}

private[agreement] object CorrectionSource {
  /** `again` for a TMDB or venue lookup a receipt read; any other read moved. */
  def lookupsOnly(again: Dependency => Option[Long]): (Dependency, Long) => Boolean = {
    case (read: Dependency.Lookup, answered) => again(read).contains(answered)
    case _                                   => false
  }

  /** The families' questions among `waits` not `tried` yet. */
  def unasked(waits: Option[Set[Question]], tried: Question => Boolean): Set[Question] =
    waits.fold(Set.empty[Question])(_.filter { case question: Question.Family => !tried(question); case _ => false })
}
