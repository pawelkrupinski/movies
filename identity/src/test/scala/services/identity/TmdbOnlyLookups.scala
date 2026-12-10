package services.identity

import models.TmdbId
import services.identity.agreement.NoVenueDetails
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CandidateQuery, Hit}

/** TMDB alone answering, as the worker wires it: no venue detail page for any listing ([[NoVenueDetails]]), TMDB's searches and
 *  film reads as `searches` and `films` say (a closure may count its asks or turn a gap into an answer between two reads). */
final class TmdbOnlyLookups(searches: CandidateQuery => Answer[Seq[Hit]], films: TmdbId => Answer[Option[Film]])
    extends ForwardingIdentityLookups(NoVenueDetails) {
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = searches(query)
  override def film(tmdbId: TmdbId): Answer[Option[Film]]             = films(tmdbId)
}
