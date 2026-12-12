package services.cinemas.pl


import models.*
import services.cinemas.common.ScraperParse
import services.cinemas.common.{ListingLedger, ScrapedSlot, SingleSiteScraper, SlotsToMovies}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead}

/**
 * Kino Diana (Prudnik). Its ticketing site biletykinodiana.pl is a Ticket
 * Manager box office ([[TicketManagerFeed]]); its titles are ALL-CAPS with a
 * trailing format tag ("… - dubbing 2D"), cleaned by [[cleanTitle]] so the
 * variants of one film merge. Previously scraped from
 * Filmweb, which had silently gone empty for the venue (every poll returned
 * `[]` → zero showtimes on /uptime).
 */
class KinoDianaClient(http: HttpFetch, override val cinema: Cinema = KinoDiana)
    extends SingleSiteScraper {

  import KinoDianaClient._

  protected def siteUrl: String = BaseUrl

  // The feed IS the listing: a failed fetch fails the scrape (red), not an empty one.
  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    SlotsToMovies.basic(parseFeed(HttpRead.page(http, FeedUrl)), cinema)
}

object KinoDianaClient {

  val BaseUrl = "https://biletykinodiana.pl"
  val FeedUrl = TicketManagerFeed.feedUrl(s"$BaseUrl/")

  /** One slot per screening in the feed: the cleaned title, its booking link, the poster of its card, and the version
    * its billed title tags ("… - dubbing 2D" -> DUB, 2D). */
  private[cinemas] def parseFeed(body: String): Seq[ScrapedSlot] =
    TicketManagerFeed.screenings(body, s"$BaseUrl/").map { s =>
      ScrapedSlot(cleanTitle(s.billedTitle), s.dateTime, s.bookingUrl, posterUrl = s.posterUrl, format = FormatTags.extractFormatTags(s.billedTitle)._2)
    }

  /** Strip the trailing format tag and sentence-case the ALL-CAPS title so
   *  variants merge and the result reads like the other sources. */
  private[cinemas] def cleanTitle(raw: String): String =
    ScraperParse.sentenceCase(FormatTags.stripFormatTags(raw))
}
