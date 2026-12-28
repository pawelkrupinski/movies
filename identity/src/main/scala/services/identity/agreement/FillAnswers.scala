package services.identity.agreement

import models.TmdbId
import scala.collection.mutable

import services.identity.measures.{Evidence, Film, IdentityMeasures, Listing, MeasuredListing}
import services.identity.vocabulary.{Answer, Dependency, DetailFacts, Question, VoterFamily}

/** What a cluster's FILL reads besides its evidence nodes ([[FillTake.filled]]), as `held` holds it, each answer noted in
 *  `receipt`: TMDB's records' aspects ([[tmdb]]), the venues' pages, the families' house productions and the question
 *  memory's attempts, each a key. */
private[agreement] final class FillAnswers(held: HeldAnswers, receipt: mutable.Map[Dependency, Long]) {
  val tmdb = new HeldLookups(held, Dependency.Via.Tmdb, receipt)
  /** The listing's venue's page, read of the venues' lookups, in no receipt. */
  def page(listing: Listing): Option[DetailFacts]   = held(HeldLookups.Page(Dependency.Via.Venues, listing)).answered.flatten
  /** The cast TMDB credits `film` with, if known. */
  def castOf(film: TmdbId): Option[Seq[String]]        = tmdb.castOf(film).answered.flatten
  /** The listing as the model measures it, its venue's page read: what the broadcast join reads. */
  def measured(listing: Listing): MeasuredListing   = Evidence.of(listing, page(listing)).measured
  def attempted(question: Question): Boolean        = held(HeldAnswers.Attempted(question))
  /** The house productions the `families`' searches of the `listings`' titles find ([[AgreementCandidates.productionsIn]]),
   *  `Unknown` while a question not answered on the way is not attempted yet; each gap noted in `asked`. */
  def productions(listings: Seq[Listing], families: Seq[VoterFamily], asked: mutable.Set[Question]): Answer[Seq[Film]] = {
    val found = AgreementCandidates.productionsIn(queriesOf(listings), families,
      [A] => (keys: Seq[FamilyKeys.FamilyKey[A]]) => { held.hold(keys); keys.map(held(_)) }, asked, Some(receipt))
    if found.gaps.exists(!attempted(_)) then Answer.Unknown else Answer.Known(found.films)
  }
  /** Is a record of the billed work dated by its year alone, its day still to be read before the broadcast join
   *  decides ([[AgreementCandidates.undatedOf]])? Its attempt noted in the receipt. */
  def undated(film: TmdbId): Boolean = {
    val tried = attempted(Question.Record(film))
    receipt(Dependency.Attempted(Question.Record(film))) = Dependency.digest(if tried then Dependency.AttemptMade else Dependency.AttemptNotMade)
    tmdb.dayOf(film).isAwaited && !tried
  }

  /** The listings' search queries, each listing as the model measures it ([[measured]]): what the productions search. */
  private def queriesOf(listings: Seq[Listing]): Seq[String] = {
    held.hold(listings.map(HeldLookups.Page(Dependency.Via.Venues, _)))
    listings.flatMap(listing => IdentityMeasures.searchQueries(measured(listing))).distinct
  }
}
