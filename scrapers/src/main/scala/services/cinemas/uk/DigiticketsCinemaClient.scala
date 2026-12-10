package services.cinemas.uk

import java.time.Instant

import models.*
import tools.HttpFetch

/**
 * A cinema selling on a Digitickets portal of its own category (`data/uk/roster.json` primary `digiticketsCinema`: Tower Mill, Heart of
 * Hawick on Live Borders' portal, `https://liveborders.digitickets.co.uk`): the Films category's page links each film's event page, and
 * an event page prints the film's days and times, running time, certificate, cast and synopsis as the venue wrote them
 * ([[DigiticketsCinemaParser]]). The portal's own session picker (a form post after choosing tickets) is never needed. The scrape is
 * CHUNKED, the category the plan and each event page a chunk of its own.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class DigiticketsCinemaClient(
  source:   HttpFetch,
  origin:   String,
  categoryPath: String,
  venue:    Cinema,
  clock:    () => Instant
) extends CategoryChunkedClient(source, origin, categoryPath, venue, clock) {

  protected def filmPaths(categoryHtml: String): Seq[String] = DigiticketsCinemaParser.eventPaths(category, categoryHtml)

  protected def film(html: String, url: String): Option[CinemaMovie] = DigiticketsCinemaParser.event(html, url, cinema, today)
}
