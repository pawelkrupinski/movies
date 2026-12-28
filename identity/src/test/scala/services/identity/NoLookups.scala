package services.identity

import models.TmdbId
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery}

/** Lookups that know nothing: no venue page, no search hit, no film record. What a spec needs when the answers do not matter. */
open class NoLookups extends IdentityLookups {
  def hasDetail(l: Listing)         = false
  def detail(l: Listing)            = Answer.Known(None)
  def candidates(q: CandidateQuery) = Answer.Known(Nil)
  def film(id: TmdbId)              = Answer.Known(None)
}

object NoLookups extends NoLookups
