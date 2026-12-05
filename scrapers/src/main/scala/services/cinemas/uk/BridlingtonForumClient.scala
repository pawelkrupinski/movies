package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.CinemaScraper
import tools.{HttpFetch, HttpRead}

/**
 * The Forum Bridlington's cinema (`data/uk/roster.json` primary `bridlingtonForum`, the site's origin; [[BridlingtonForumParser]]):
 * the site's cinema page names the films and their box-office ids, the box office's start page holds every screening on sale in
 * one request, and the page of each film with screenings adds its credits and synopsis: 2 + N requests, never one for a day. A
 * card with no screening on sale (a film coming soon) is no listing and has no page request.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class BridlingtonForumClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  override def scrapeHosts: Set[String] = super.scrapeHosts ++ CinemaScraper.hostsOf(BridlingtonForumClient.BoxOffice)

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val cards    = BridlingtonForumParser.cards(page("/cinema"), base)
    val screened = BridlingtonForumParser.screenings(HttpRead.page(http, s"${BridlingtonForumClient.BoxOffice}/start"), s"${BridlingtonForumClient.BoxOffice}/book", today)
    val listed   = BridlingtonForumParser.listed(cards, screened)
    BridlingtonForumParser.films(listed, listed.map(_.card.pageUrl.map(HttpRead.page(http, _))), cinema)
  }
}

object BridlingtonForumClient {
  /** Where the Forum sells its tickets: Internet Ticketing's site `FORBRI`. */
  val BoxOffice = "https://eu.internet-ticketing.com/sales/FORBRI"
}
