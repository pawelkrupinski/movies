package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail, ListingLedger}
import tools.{HttpFetch, HttpRead}

/**
 * A venue read off its own cinema site (`UkFeed.OriginSite`: Glitterfish, Reel Jacro): the site's origin is the venue's
 * base URL, the listing is read from pages of it, and the scrape reads the clock once, at its root, for the day its
 * sessions are cut from. A failure throws: the scrape fails and the venue keeps its last listing.
 */
abstract class OriginSiteClient(
  source:              HttpFetch,
  origin:              String,
  override val cinema: Cinema,
  now:                 () => Instant
) extends OriginSiteReads(source, origin) {

  /** The scrape's one reading of the clock: the day its sessions are cut from. */
  final def fetch()(using ListingLedger): Seq[CinemaMovie] = films(LocalDate.ofInstant(now(), TimeZones.UnitedKingdom))

  /** The venue's films with their showtimes from `today` on. */
  protected def films(today: LocalDate): Seq[CinemaMovie]

  /** A film page of the venue's own site, parsed ([[DetailFetchOutcome.ownSitePage]]): a `ref` off the site has no detail. */
  protected final def ownSiteDetail(ref: String)(parse: String => FilmDetail): Option[FilmDetail] = DetailFetchOutcome.ownSitePage(http, ref, scrapeHosts)(parse)
}

/** An [[OriginSiteClient]] whose films' pages are read afterwards, one film at a time ([[DetailEnricher]]). */
abstract class OriginSiteDetailClient(source: HttpFetch, origin: String, venue: Cinema, clock: () => Instant)
  extends OriginSiteClient(source, origin, venue, clock) with DetailEnricher

/** What every venue read off its own site shares: the origin as the base URL, its host and the pages read from it. */
trait OriginSiteReads(protected val http: HttpFetch, origin: String) extends CinemaScraper {

  protected val base: String = origin.stripSuffix("/")

  /** Other sites the scrape reads besides the venue's own (a ticketing API, a box office), whose hosts it may fetch. */
  protected def otherSites: Seq[String] = Nil

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(base +: otherSites*)

  override def sourceUrl: Option[String] = Some(base + "/")

  /** A page of the site, by its path from the venue's base URL (with any header the site needs: a language, an accept). */
  protected final def page(path: String, headers: Map[String, String] = Map.empty): String = HttpRead.page(http, base + path, headers)
}
