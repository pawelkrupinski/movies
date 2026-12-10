package services.cinemas.common

import java.time.LocalDate

import models.{CinemaMovie, Source}

/** Why a venue's only source is not scraped: the source, and since when and why it was retired. */
final class SourceRetired(val source: String, val why: String, val since: LocalDate)
  extends RuntimeException(s"$source retired: $why; awaiting this venue's own-site scraper")

/**
 * A venue whose only source has been RETIRED, kept with all its data until it gets a scraper of its own (the owner,
 * 2026-12-03, on flicks.co.uk: "retire flicks but keep the cinemas data", "make them fail until implemented").
 *
 *  - Its listing is never read: [[fetch]] fails at once, asking nothing, and [[awaitingSource]] keeps the worker from
 *    scheduling it at all, so no scrape fails or pages. A venue nothing scrapes keeps its stored listing (a scrape
 *    that never runs records nothing) until its showtimes pass, and stays on its page; once they have all passed it drops from every list
 *    users see (`models.ListedVenues`, over `models.UnscrapedVenues`, the checked list of every such venue).
 *  - Its films' detail pages are still read as the retired client read them (`details`, the retired client's [[DetailEnricher]]): the
 *    facts already gathered for its listings, which identity decides on, stay as they were.
 */
final class RetiredSourceScraper(retired: CinemaScraper, details: DetailEnricher, reason: => SourceRetired)
  extends DelegatingCinemaScraper(retired) with DetailEnricher {
  def fetch()(using ListingLedger): Seq[CinemaMovie]              = throw reason
  /** Why this venue is not scraped: the retired source, since when and why (`models.UnscrapedVenues`' row). */
  def retirement: SourceRetired              = reason
  override def awaitingSource: Boolean       = true
  override def maxFetchAttempts: Int         = 1
  override def chunkedScraper: Option[ChunkedCinemaScraper] = None // never scraped, so never fanned out in chunks
  def detailGroup: String                    = details.detailGroup
  override def detailTarget: Source          = details.detailTarget
  override def enrichmentServiceOverride: Option[String] = details.enrichmentServiceOverride
  override def defersTmdbResolution: Boolean = details.defersTmdbResolution
  override def pagesSharedAcrossVenues: Boolean = details.pagesSharedAcrossVenues
  def fetchFilmDetail(ref: String): Option[FilmDetail] = details.fetchFilmDetail(ref)
}

object RetiredSourceScraper {
  /** `client`, its listing retired: its films' detail pages still read through it. */
  def of(client: CinemaScraper & DetailEnricher, reason: => SourceRetired): RetiredSourceScraper =
    new RetiredSourceScraper(client, client, reason)
}
