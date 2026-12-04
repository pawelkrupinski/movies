package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Nickel, Clerkenwell, read off its own site (`data/uk/roster.json` primary `nickelLondon`, `https://thenickel.co.uk`):
 * the home page lists a card for every screening on sale (2026-12-04: to 2026-12-31), so the venue is ONE request, never
 * one per `/screening/N` page ([[NickelLondonParser]]).
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). The site answered a direct
 * fetch (2026-12-04); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class NickelLondonClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = NickelLondonParser.films(page("/"), base, cinema, today)
}
