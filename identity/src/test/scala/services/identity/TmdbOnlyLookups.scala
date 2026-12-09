package services.identity

import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit}

/** TMDB alone answering, as the worker wires it: no venue detail page for any listing, TMDB's searches and film reads as
 *  `searches` and `films` say (a closure may count its asks or turn a gap into an answer between two reads). */
final class TmdbOnlyLookups(searches: CandidateQuery => Answer[Seq[Hit]], films: Int => Answer[Option[Film]]) extends IdentityLookups {
  def hasDetail(listing: Listing): Boolean                  = false
  def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
  def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = searches(query)
  def film(tmdbId: Int): Answer[Option[Film]]               = films(tmdbId)
}
