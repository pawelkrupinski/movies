package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Evidence, Film, IdentityMeasures, Listing, MeasuredListing}
import services.identity.vocabulary.{Answer, Dependency, DetailFacts, Question, VoterFamily}

/** What a cluster's FILL reads besides its evidence nodes ([[FillTake.filled]]), as `held` holds it, each answer noted in
 *  `receipt` (a verdict's; none for a take, whose reads no receipt keeps -- each noted is a digest of the whole answer):
 *  TMDB's records' aspects ([[tmdb]]), the venues' pages, the families' house productions and the question memory's
 *  attempts, each a key. */
private[agreement] final class FillAnswers(held: HeldAnswers, receipt: Option[mutable.Map[Dependency, Long]]) {
  val tmdb = new HeldLookups(held, Dependency.Via.Tmdb, receipt)
  /** The `listings`' venue pages held, those not held yet read in one round ([[HeldAnswers.hold]]). */
  def holdPages(listings: Seq[Listing]): Unit       = held.hold(listings.map(HeldLookups.Page(Dependency.Via.Venues, _)))
  /** The listing's venue's page, read of the venues' lookups, in no receipt. */
  def page(listing: Listing): Option[DetailFacts]   = held(HeldLookups.Page(Dependency.Via.Venues, listing)).answered.flatten
  /** The cast TMDB credits `film` with, if known. */
  def castOf(film: Int): Option[Seq[String]]        = tmdb.castOf(film).answered.flatten
  /** The listing as the model measures it, its venue's page read: what the broadcast join reads. */
  def measured(listing: Listing): MeasuredListing   = Evidence.of(listing, page(listing)).measured
  def attempted(question: Question): Boolean        = held(HeldAnswers.Attempted(question))
  /** The house productions the `families`' searches of the `listings`' titles find ([[AgreementCandidates.productionsIn]],
   *  each hit's title read by `bills`), `Unknown` while a question not answered on the way is not attempted yet; each gap
   *  noted in `asked`. */
  def productions(listings: Seq[Listing], families: Seq[VoterFamily], asked: mutable.Set[Question],
                  bills: String => Boolean = Broadcast.billsAProduction): Answer[Seq[Film]] = {
    val found = AgreementCandidates.productionsIn(queriesOf(listings), families, new FamilyKeys.Held(_, held), asked, receipt, bills)
    if (found.gaps.exists(!attempted(_))) Answer.Unknown else Answer.Known(found.films)
  }
  /** Is a record of the billed work dated by its year alone, its day still to be read before the broadcast join
   *  decides ([[AgreementCandidates.undatedOf]])? Its attempt noted in the receipt. */
  def undated(film: Int): Boolean = {
    val tried = attempted(Question.Record(film))
    receipt.foreach(_(Dependency.Attempted(Question.Record(film))) = Dependency.digest(Dependency.attemptRead(tried)))
    tmdb.dayOf(film).isAwaited && !tried
  }

  /** The listings' search queries, each listing as the model measures it ([[measured]]): what the productions search. */
  private def queriesOf(listings: Seq[Listing]): Seq[String] = listings.flatMap(listing => IdentityMeasures.searchQueries(measured(listing))).distinct
}
