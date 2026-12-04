package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * One cinema of IMC Cinemas (Ballymena, Enniskillen, Banbridge, Newtownards), read off the chain's own site
 * (`data/uk/roster.json` primary `imc`, the venue's schedule `https://imc.ie/Schedule/<Town>/`). That page is the venue's
 * "Full Schedule": every screening on sale, today to the end of its booking window (2026-12-31 at Ballymena, 12-23 at
 * Banbridge, 2026-12-04), and the venue's advance-bookings page is a subset of it (compared at all four venues). So a venue
 * is ONE request ([[ImcCinemasParser]]), never one per day.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The site answered a direct
 * fetch (2026-12-04); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class ImcCinemasClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = ImcCinemasParser.films(page("/"), base, cinema, today)
}
