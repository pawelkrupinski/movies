package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Ultimate Picture Palace, Oxford, read off its own site (`data/uk/roster.json` primary `uppCinema`, `https://uppcinema.com`;
 * [[UltimatePicturePalaceParser]]): the what's-on page's "By date" tab lists every day the cinema has on sale with each screening and
 * its booking page, and each film's show page adds the whole title, the credits line (director, countries, year, running time, cast),
 * the synopsis and the trailer. 1 + N requests (N the films), never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired; the Savoy box office that sells its tickets
 * (`uppoxford.savoysystems.co.uk`) renders its programme by script, so the shared Savoy reader finds nothing there. A failure throws, the
 * scrape fails and the venue keeps its last listing.
 */
class UltimatePicturePalaceClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    UltimatePicturePalaceParser.listed(page("/whats-on/"), base, today)
      .map(listed => UltimatePicturePalaceParser.film(listed, HttpRead.page(http, listed.page), cinema))
}
