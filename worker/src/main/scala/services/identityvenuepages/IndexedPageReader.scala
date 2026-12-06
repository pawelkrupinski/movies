package services.identityvenuepages

import services.lookupfill.{LookupGap, LookupGaps}
import services.cinemas.common.{FilmDetail, PageReader}
import services.identity.vocabulary.ObservationReads
import tools.LookupQuery

/**
 * A page reader as the identity model reads it: from venue_pages ([[VenuePageIndex]]), never fetched here. Everything
 * but the fetch is the wrapped reader's. A page not read yet is a gap — `Answer.Unknown` to the model, which re-asks it
 * when the read is announced — never a failure and never a live fetch.
 */
final class IndexedPageReader(underlying: PageReader, index: VenuePageIndex, gaps: LookupGaps,
                              reads: ObservationReads = ObservationReads.Untracked) extends PageReader {

  override def ownVenue: Option[models.Cinema]  = underlying.ownVenue
  override def detailGroup: String              = underlying.detailGroup
  override def defersTmdbResolution: Boolean    = underlying.defersTmdbResolution
  override def sharesPage(ref: String): Boolean = underlying.sharesPage(ref)
  override def landsOnVenueSlot: Boolean        = underlying.landsOnVenueSlot

  override def fetchFilmDetail(ref: String): Option[FilmDetail] = {
    val key = VenuePageIndex.keyOf(detailGroup, ref)
    reads.read(key)
    index.answer(underlying, ref).getOrElse {
      gaps.record(LookupQuery(key)); throw new LookupGap(key)
    }
  }
}
