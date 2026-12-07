package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Royalty, Bowness-on-Windermere, read off its own site (`data/uk/roster.json` primary `royaltyBowness`,
 * `https://www.theroyaltybowness.co.uk`): the films page is the whole programme, every film with every day it shows, its running time,
 * certificate, synopsis, director, cast, poster and trailer ([[RoyaltyBownessParser]]). A scrape is that one request.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class RoyaltyBownessClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = RoyaltyBownessParser.films(page("/films/"), base, cinema, today)
}
