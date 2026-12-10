package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}

import models.*
import services.cinemas.common.{BookedScreening, ScrapeHorizon, SlotsToMovies}
import services.cinemas.uk.TicketTailorPages.{Billing, Event, Occurrence}
import tools.HttpFetch

/**
 * A cinema that sells through its own Ticket Tailor organiser page (the IMAX Theatre at Glasgow Science Centre, `data/uk/roster.json`
 * primary `ticketTailor`, the page's URL `https://www.tickettailor.com/events/<organiser>`): the page lists the events, each event's
 * `/select-date` page every day and time it sells ([[TicketTailorPages]]), and its own page the description and picture, read once for
 * a film that sells as several events (the Dune Part Three preview and its run). An event's title carries the film, its format and its
 * certificate ([[TicketTailorPages.billing]]). Ticket Tailor prints no running time, people or year, and the site's trailer and
 * genre are not on these pages, so none is carried.
 *
 * flicks.co.uk, the venue's only source until now, is retired. Pages answered a direct fetch with the project's own User-Agent
 * (2026-12-06). A failure throws, the scrape fails and the venue keeps its last listing.
 */
class TicketTailorClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  private final case class Slot(billing: Billing, dateTime: LocalDateTime, booking: Option[String], format: List[String]) extends BookedScreening

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val events = TicketTailorPages.events(page(""))
    require(events.nonEmpty, s"$base lists no events: the page changed")
    val billed = events.map(event => event -> TicketTailorPages.billing(event.title))
    val slots  = billed.flatMap { case (event, billing) => withinHorizon(today, occurrencesOf(event))
      .map(o => Slot(billing, o.dateTime, Some(o.bookingUrl), billing.formats)) }
    SlotsToMovies.fold(slots, _.billing.title, _.showtime)((title, group, showtimes) => {
      val event               = eventTitled(billed, title)
      val (synopsis, picture) = TicketTailorPages.description(page(s"/${event.id}"))
      CinemaMovie(Movie(title = title), cinema, posterUrl = picture, filmUrl = Some(s"$base/${event.id}"), synopsis = synopsis,
        showtimes = showtimes, ageRating = group.flatMap(_.billing.certificate).headOption)
    })
  }

  private def withinHorizon(today: LocalDate, occurrences: Seq[Occurrence]): Seq[Occurrence] =
    occurrences.filter(o => ScrapeHorizon.includes(today)(o.dateTime.toLocalDate))

  private def eventTitled(billed: Seq[(Event, Billing)], title: String): Event =
    billed.collectFirst { case (event, billing) if billing.title == title => event }
      .getOrElse(throw new IllegalStateException(s"TicketTailor: no event billed as \"$title\""))

  private def occurrencesOf(event: Event): Seq[Occurrence] = TicketTailorPages.occurrences(page(s"/${event.id}/select-date"))
}
