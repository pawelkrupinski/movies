package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, DetailFacts}

/** `inner`, a listings site's catalogue entry linked as a listing's page read as no page at all ([[AgreementCandidates.uncatalogued]]). */
private[agreement] final class CatalogueBlind(inner: IdentityLookups) extends services.identity.ForwardingIdentityLookups(inner) {
  private def entry(listing: Listing) = listing.page.exists(services.identity.measures.SourceReliability.listingsSiteEntry)
  override def hasDetail(listing: Listing): Boolean                  = !entry(listing) && inner.hasDetail(listing)
  override def detail(listing: Listing): Answer[Option[DetailFacts]] = if entry(listing) then Answer.Known(None) else inner.detail(listing)
}
