package services.cinemas.common

import models.Cinema

/** Base for every WRAPPER of a [[PageReader]]: `reader` answers for all of it, forwarded in ONE place, so a member added
 *  to the trait reaches every wrapper ([[DelegatingCinemaScraper]] is the listing side's). */
trait DelegatingPageReader extends PageReader {
  protected def reader: PageReader

  override def ownVenue: Option[Cinema]                     = reader.ownVenue
  override def detailGroup: String                          = reader.detailGroup
  override def defersTmdbResolution: Boolean                = reader.defersTmdbResolution
  override def landsOnVenueSlot: Boolean                    = reader.landsOnVenueSlot
  override def sharesPage(ref: String): Boolean             = reader.sharesPage(ref)
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = reader.fetchFilmDetail(ref)
}
