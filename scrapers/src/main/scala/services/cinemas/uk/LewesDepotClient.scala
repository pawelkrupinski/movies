package services.cinemas.uk

import java.time.Instant

import models.*
import services.cinemas.common.ListingLedger
import tools.HttpFetch

/**
 * The Depot, Lewes, read off its own site ([[LewesDepotParser]]): its home page, calendar, coming-up and event-cinema pages say
 * which films it has, and each film's own page lists every screening and the facts the listings lack. 4 + N requests (N is every
 * film and event the listings link, ~65 on 2026-12-05, of which the events are no film and give nothing); never one for a day.
 *
 * A page takes 1-1.6 s to render, so the N pages outlast a scrape's 45 s budget (the venue was red from 2026-12-05 for it), and the
 * site stalls when asked for four at once: the scrape is CHUNKED, the four listings the plan and each film page a chunk of its own.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class LewesDepotClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginChunkedClient(source, origin, venue, clock) {

  def planChunks()(using ListingLedger): Seq[String] =
    Seq("/", "/whats-on/calendar", "/whats-on/coming-up", "/whats-on/event-cinema")
      .flatMap(path => LewesDepotParser.filmUrls(page(path), base)).map(_.stripPrefix(base)).distinct

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    LewesDepotParser.film(page(path), base + path, cinema, today).toSeq
}
