package services.identityvenuepages

import services.lookupfill.{LookupGaps, VenueDetails}
import services.cinemas.common.PageReader
import services.identity.vocabulary.ObservationReads

/** A listing's venue detail as venue_pages holds it ([[VenuePageIndex]]): each page reader read through the index, never
 *  fetched ([[IndexedPageReader]]) -- a page not read yet is a gap, counted by one [[LookupGaps]] -- each read named to
 *  `reads` as its listing's page question's. */
object VenuePageDetails {
  def of(readers: Seq[PageReader], index: VenuePageIndex, reads: ObservationReads = ObservationReads.Untracked): VenueDetails = {
    val gaps = new LookupGaps
    new VenueDetails(readers.map(new IndexedPageReader(_, index, gaps)), gaps, reads)
  }
}
