package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.FilmDetail
import tools.{HttpFetch, HttpRead}

/**
 * Gwyn Hall, Neath, read off its own site's events plugin ([[GwynHallParser]]): ONE request for the whole programme, the
 * plugin's REST list of every film and event-cinema event from today on, each with every screening. The event pages, which
 * state the age rating, cast, director and trailer the list lacks, are read afterwards one film at a time
 * ([[fetchFilmDetail]]), not with the listing.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class GwynHallClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    GwynHallParser.films(HttpRead.page(http, GwynHallClient.eventsUrl(base, today)), cinema, today)

  /** One group a venue: an event page is the venue's own. */
  override val detailGroup: String = s"gwyn-hall|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the event's page. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(GwynHallParser.detail)
}

object GwynHallClient {
  /** The plugin's list of the programme's films and event cinema from `today` on. */
  def eventsUrl(base: String, today: LocalDate): String =
    s"$base/wp-json/bigwave-events/v1/events?what=cinema,event-cinema&date_from=$today&limit=-1"
}
