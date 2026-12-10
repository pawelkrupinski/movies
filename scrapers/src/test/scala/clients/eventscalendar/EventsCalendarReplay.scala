package clients.eventscalendar

import clients.tools.AskedHttpFetch
import models.{Cinema, CinemaMovie}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.EventsCalendarCinemaClient

import java.time.Instant
import scala.jdk.CollectionConverters._

/** One EventsCalendarCinemaClient scrape replayed from the captured calendars, with the requests it made, in order. */
object EventsCalendarReplay {
  final case class Scrape(films: Seq[CinemaMovie], asked: Seq[String]) {
    val byTitle: Map[String, CinemaMovie] = films.map(f => f.movie.title -> f).toMap
  }

  def scrape(base: String, cinema: Cinema, at: Instant, category: Option[String] = None): Scrape = {
    val http  = new AskedHttpFetch("events-calendar")
    val films = new EventsCalendarCinemaClient(http, base, cinema, () => at, category).fetch()
    Scrape(films, http.asked.asScala.toSeq)
  }
}
