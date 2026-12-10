package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.CinemaScraper
import tools.HttpFetch

/**
 * One cinema of Electric Cinema (Portobello, White City), read off the data file its site's programme pages draw
 * (`data/uk/roster.json` primary `electricCinema`, the venue's cinema id on the site and its origin): ONE request for both
 * venues' whole programme ([[ElectricCinemaParser]]; 22 days at 2026-12-04), never one per day or per film.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class ElectricCinemaClient(
  source:   HttpFetch,
  cinemaId: ElectricCinemaId,
  origin:   String,
  venue:    Cinema,
  clock:    () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  /** The chain's one data file holds both venues, so the cinema id is what tells their listings apart. */
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(origin)}/data/data.json#$cinemaId")

  protected def films(today: LocalDate): Seq[CinemaMovie] = ElectricCinemaParser.films(page("/data/data.json"), cinemaId, base, cinema, today)
}
