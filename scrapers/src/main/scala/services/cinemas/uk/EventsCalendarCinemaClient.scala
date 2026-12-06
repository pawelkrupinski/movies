package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * A cinema whose programme is a WordPress "The Events Calendar" calendar, read off its public REST list
 * (`data/uk/roster.json` primary `eventsCalendarCinema`, the site's origin with the WordPress path: Totnes Cinema,
 * `https://totnescinema.co.uk/03`; [[EventsCalendarCinemaParser]]). The list from today on is paged by 50: the first page says how
 * many there are, so a programme is 1 + (pages - 1) requests, every day the calendar publishes, never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class EventsCalendarCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant,
  category: Option[String] = None
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val first = HttpRead.page(http, EventsCalendarCinemaClient.eventsUrl(base, today, 1, category))
    val rest  = (2 to EventsCalendarCinemaParser.totalPages(first)).map(n => HttpRead.page(http, EventsCalendarCinemaClient.eventsUrl(base, today, n, category)))
    EventsCalendarCinemaParser.films(first +: rest, cinema, today)
  }
}

object EventsCalendarCinemaClient {
  def eventsUrl(base: String, today: LocalDate, page: Int, category: Option[String] = None): String =
    s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=$today&page=$page${category.fold("")(c => s"&categories=$c")}"
}
