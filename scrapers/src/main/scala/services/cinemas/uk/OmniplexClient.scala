package services.cinemas.uk

import tools.LibraryEquality.given

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{ScrapeHorizon, SlotsToMovies}

/**
 * One cinema of Omniplex, read off the chain's own site (`data/uk/roster.json` primary `omniplex`, the venue's page
 * `https://www.omniplexcinemas.co.uk/cinema/showtimes/<venue>`). The site answers one DAY per page, but its page names
 * every day the venue has a screening on in its own calendar ([[OmniplexParser.calendar]]: the dates its date picker
 * enables), event cinema months beyond the fortnight's programme included (Royal Ballet relays to 2027-05-25,
 * 2026-12-03). So the scrape is the venue's page (today, and the calendar) and one request for each OTHER day of the
 * calendar within [[ScrapeHorizon]]: never a blind day-by-day walk, and no day with no screening is asked for. A day
 * past the calendar's last answers "nothing matches your filters" (2026-12-03: Sunderland 2027-05-26 on, Bangor
 * 2027-01-09 on were asked and are empty), a day of the calendar always has screenings.
 *
 * The site has no multi-day or chain-wide answer: its film pages list one film's days for the one venue, as many requests.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a
 * direct fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and the
 * venue keeps its last listing.
 */
class OmniplexClient(
  source: tools.HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  override def sourceUrl: Option[String] = Some(base)

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val home     = page("")
    val shown    = OmniplexParser.shownDay(home)
    val dayPages = OmniplexParser.daysToAsk(OmniplexParser.calendar(home), shown, ScrapeHorizon.includes(today)).map(day => day -> page(s"?action=processFilters&filterDate=$day"))
    dayPages.foreach { case (day, html) => require(OmniplexParser.shownDay(html) == day, s"the Omniplex page asked for $day prints ${OmniplexParser.shownDay(html)} — the site ignored the date") }
    val read = (home +: dayPages.map(_._2)).flatMap(OmniplexParser.films(_, base, cinema))
    SlotsToMovies.mergeMovies(read, _.filmUrl)
  }
}
