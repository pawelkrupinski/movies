package services.identity

import models.TmdbId
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit}

/** The venues' own detail pages: whether a listing's venue publishes one, and what it states. Every [[IdentityLookups]]
 *  answers them; the worker's reader of venue_pages answers them alone (`lookupfill.VenueDetails`). */
trait VenuePages {
  /** Whether the listing's venue publishes a detail page the source can answer for. */
  def hasDetail(listing: Listing): Boolean
  /** The venue's own detail page for the listing. */
  def detail(listing: Listing): Answer[Option[DetailFacts]]
  /** The pages a caller is about to ask, one by one ([[IdentityLookups.prefetch]]'s pages). */
  def prefetchPages(listings: Iterable[Listing]): Unit = ()
  /** The asks a [[prefetchPages]] was for have been asked. */
  def prefetchAnswered(): Unit = ()
}

/** `pages` alone as lookups: TMDB's searches and records unknown, a film's cast and description none to go on. What the
 *  worker hands the agreement stage as its venues' lookups, and what the stage reads any lookups it is handed there as
 *  ([[agreement.AgreementEvidence.venues]]): a harness handing one lookups for both roles reads as production reads. */
final class VenuePageLookups(pages: VenuePages) extends IdentityLookups {
  def hasDetail(listing: Listing): Boolean                  = pages.hasDetail(listing)
  def detail(listing: Listing): Answer[Option[DetailFacts]] = pages.detail(listing)
  override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit =
    pages.prefetchPages(details)
  override def prefetchAnswered(): Unit                     = pages.prefetchAnswered()
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = Answer.Unknown
  def film(tmdbId: TmdbId): Answer[Option[Film]]            = Answer.Unknown
}

