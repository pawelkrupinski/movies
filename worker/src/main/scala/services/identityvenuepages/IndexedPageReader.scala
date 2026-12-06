package services.identityvenuepages

import services.lookupfill.LookupGap
import services.cinemas.common.{FilmDetail, PageReader}

/**
 * A page reader as the identity model reads it: from venue_pages ([[VenuePageIndex]]), never fetched here. Everything
 * but the fetch is the wrapped reader's. A page not read yet is a gap — `Answer.Unknown` to the model, which re-asks it
 * when the read is announced — never a failure and never a live fetch.
 */
final class IndexedPageReader(underlying: PageReader, index: VenuePageIndex) extends PageReader {

  override def ownVenue: Option[models.Cinema]  = underlying.ownVenue
  override def detailGroup: String              = underlying.detailGroup
  override def defersTmdbResolution: Boolean    = underlying.defersTmdbResolution
  override def sharesPage(ref: String): Boolean = underlying.sharesPage(ref)
  override def landsOnVenueSlot: Boolean        = underlying.landsOnVenueSlot

  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    index.answer(underlying, ref).getOrElse(throw new LookupGap(VenuePageIndex.keyOf(detailGroup, ref)))
}
