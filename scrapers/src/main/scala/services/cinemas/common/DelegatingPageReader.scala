package services.cinemas.common

import models.{Cinema, Source}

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

/**
 * The film-page side of a scraper wrapped around a client that reads its films' pages: `details` answers for all of it.
 * The worker finds what reads a venue's pages among its scrapers BY TYPE (`DetailWiring.detailEnrichers`), so a venue's
 * scraper that wraps a [[DetailEnricher]] and is none itself drops every fact those pages state.
 */
trait DelegatingDetails extends DelegatingPageReader with DetailEnricher {
  protected def details: DetailEnricher
  protected final def reader: PageReader = details

  override def detailTarget: Source                      = details.detailTarget
  override def enrichmentServiceOverride: Option[String] = details.enrichmentServiceOverride
  override def pagesSharedAcrossVenues: Boolean          = details.pagesSharedAcrossVenues
}
