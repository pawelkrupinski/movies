package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}

import models.*
import services.cinemas.common.{BookedScreening, ScrapeHorizon, SlotsToMovies}
import services.cinemas.common.CinemaScraper
import services.cinemas.uk.HailshamPavilionParser.{Card, EventPage}
import tools.{HttpFetch, HttpRead}

/**
 * The Hailsham Pavilion, read off its own site (`data/uk/roster.json` primary `hailshamPavilion`, `https://hailshampavilion.co.uk`):
 * the programme's pages (`?et_blog`, one request a page) list every screening the venue has announced, to September 2027; each
 * screening's own page gives the film's details ([[HailshamPavilionParser]]) and links the venue's Ticket Tailor page for the days and
 * times it sells ([[TicketTailorPages]]). A film on one day with no such link shows on the day and time the page prints. Concerts, live
 * acts and talks are not read; event cinema (opera, ballet, NT Live) and the film club are screenings.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class HailshamPavilionClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  override def scrapeHosts: Set[String] = super.scrapeHosts ++ CinemaScraper.hostsOf(TicketTailorPages.Origin)

  private final case class Slot(event: EventPage, dateTime: LocalDateTime, booking: Option[String], format: List[String]) extends BookedScreening

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val cards = programmeCards()
    require(cards.nonEmpty, s"$base lists no screenings: the site changed")
    val slots = cards.flatMap { card =>
      val event = HailshamPavilionParser.eventPage(page(card.url.stripPrefix(base)), card)
      showings(event).filter(showing => ScrapeHorizon.includes(today)(showing._1.toLocalDate)).map { case (dateTime, booking) => Slot(event, dateTime, booking, event.billing.formats) }
    }
    SlotsToMovies.fold(slots, _.event.billing.title, _.showtime)((title, group, showtimes) =>
      group.head.event.detail(CinemaMovie(Movie(title = title), cinema, showtimes = showtimes)))
  }

  /** Every card of every programme page, in the site's order. */
  private def programmeCards(): Seq[Card] = {
    val first = page("/")
    Iterator.unfold(Option(first))(_.map(html => (html, HailshamPavilionParser.nextPage(html).map(HttpRead.page(http, _)))))
      .flatMap(HailshamPavilionParser.cards).toSeq
  }

  /** When an event shows: the days Ticket Tailor sells if the page links it, else the one day and time the page prints. */
  private def showings(event: EventPage): Seq[(LocalDateTime, Option[String])] =
    event.bookingPage match {
      case Some(url) => TicketTailorPages.occurrences(HttpRead.page(http, url)).map(o => (o.dateTime, Some(o.bookingUrl)))
      case None      => event.own.map(dateTime => (dateTime, None)).toSeq
    }
}
