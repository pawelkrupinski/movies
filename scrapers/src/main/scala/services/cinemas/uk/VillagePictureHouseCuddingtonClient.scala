package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Village Picture House, Cuddington (Buckinghamshire, the Bernard Hall), read off the village's own site (`data/uk/roster.json` primary
 * `villagePictureHouseCuddington`, `https://cuddingtonvillage.com`): its cinema page is an article for each film it has announced, with the
 * day and time, year, certificate, running time, cast, director, synopsis, poster and trailer ([[VillagePictureHouseCuddingtonParser]]). A
 * scrape is that one request. A booking link is the film's own ticket page, kept and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class VillagePictureHouseCuddingtonClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = VillagePictureHouseCuddingtonParser.films(page("/cinema"), base, cinema, today)
}
