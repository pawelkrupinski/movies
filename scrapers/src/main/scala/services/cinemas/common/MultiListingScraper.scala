package services.cinemas.common

import models.{Cinema, CinemaMovie}
import models.EmptyListing

/**
 * One venue that its source lists more than once — Końskie's culture centre has
 * a biletyna page per hall ("sala kinowa", "sala widowiskowa"). Each listing is
 * scraped by its own client, stamped for this ONE cinema, and a film screened in
 * both halls becomes one film with both halls' showtimes. Two roster entries
 * would show one venue twice under two names, which the roster audit refuses.
 *
 * Every listing must answer: a failing one fails the fetch (and is retried), so
 * a hall is never silently pruned for the other hall's programme.
 */
class MultiListingScraper(override val cinema: Cinema, val listings: Seq[CinemaScraper]) extends CinemaScraper {
  private val firstListing: CinemaScraper =
    listings.headOption.getOrElse(throw new IllegalArgumentException(s"${cinema.displayName}: no listings"))
  require(listings.forall(_.cinema == cinema), s"${cinema.displayName}: every listing must scrape this cinema")

  def scrapeHosts: Set[String] = listings.flatMap(_.scrapeHosts).toSet
  override def maxFetchAttempts: Int = listings.foldLeft(firstListing.maxFetchAttempts)((most, listing) => math.max(most, listing.maxFetchAttempts))
  /** Awaiting a source only when every listing is: one listing still read is a venue scraped. */
  override def awaitingSource: Boolean = listings.forall(_.awaitingSource)
  override def listingFeed: ListingFeed = ListingFeed.of(listings.map(_.listingFeed))
  override def listingStructure: ListingStructure = ListingStructure.of(listings.map(_.listingStructure))
  override def emptyListing: EmptyListing = EmptyListing.of(listings.map(_.emptyListing))
  /** The client reading the listings (`BiletynaClient` for Końskie's two halls), not this combinator. */
  override def clientName: String = firstListing.clientName
  override def sourceUrlResolving: Option[SourceUrlResolving] = listings.flatMap(_.sourceUrlResolving).headOption
  /** The first listing's reader of the venue's film pages, if one reads them. */
  override def filmPageReader: Option[DetailEnricher] = listings.flatMap(_.filmPageReader).headOption
  override def sourceUrl: Option[String] = listings.flatMap(_.sourceUrl).headOption
  /** The listings' keys together. The roster audit reads [[listings]] to hold
   *  each one unique on its own. */
  override def sourceKey: Option[String] = Some(listings.flatMap(_.sourceKey).mkString(" + ")).filter(_.nonEmpty)
  /** The first listing a chain knows — the online roster audit looks the venue up by it. */
  override def chainVenueId: Option[ChainVenueId] = listings.flatMap(_.chainVenueId).headOption

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    listings.flatMap(_.fetch()).groupBy(_.movie.title).values.toSeq.flatMap { same =>
      same.headOption.map(_.copy(showtimes = same.flatMap(_.showtimes).distinct.sortBy(_.dateTime)))
    }.sortBy(_.movie.title)
}
