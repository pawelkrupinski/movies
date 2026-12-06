package services.identityvenuepages

import services.lookupfill.{TmdbIdentityLookups, VenueDetails}
import services.cinemas.common.PageReader
import services.identity.vocabulary.ObservationReads

/** A listing's venue detail as venue_pages holds it ([[VenuePageIndex]]): each page reader read through the index, never
 *  fetched ([[IndexedPageReader]]) -- a page not read yet is a gap, its read failing ([[services.lookupfill.LookupGap]])
 *  and so `Unknown` -- each read named to `reads` as its listing's page question's. */
object VenuePageDetails {
  def of(readers: Seq[PageReader], index: VenuePageIndex, reads: ObservationReads = ObservationReads.Untracked): VenueDetails =
    new VenueDetails(readers.map(new IndexedPageReader(_, index)), TmdbIdentityLookups.NoGaps, reads)
}
