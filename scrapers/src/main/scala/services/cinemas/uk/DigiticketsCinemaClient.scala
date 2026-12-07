package services.cinemas.uk

import java.time.Instant

import models.*
import services.cinemas.common.ListingLedger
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
  category: String,
  venue:    Cinema,
  clock:    () => Instant
) extends OriginChunkedClient(source, origin, venue, clock) {

  def planChunks()(using ListingLedger): Seq[String] = DigiticketsCinemaParser.eventPaths(category, page(category))

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    DigiticketsCinemaParser.event(page(path), base + path, cinema, today).toSeq
}
