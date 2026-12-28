package services.cinemas.uk

import java.time.Instant

import scala.annotation.tailrec

import models.*
import services.cinemas.common.ListingLedger
import tools.{HttpFetch, HttpRead}

/**
 * The Corn Exchange, King's Lynn, read off its own site (`data/uk/roster.json` primary `kingsLynnCornExchange`,
 * `https://kingslynncornexchange.co.uk`): the what's-on page loads its cards in pages of 21 through a form POST the page itself makes
 * (department Cinema, no date range: everything on sale, "Further ahead" included), and each event's page lists every screening with its
 * booking link ([[KingsLynnCornExchangeParser]]). So the programme is the list's pages and one request per event page, never one per
 * day; the scrape is CHUNKED, the list the plan and each event page a chunk of its own.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class KingsLynnCornExchangeClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginChunkedClient(source, origin, venue, clock) {

  def planChunks()(using ListingLedger): Seq[String] = listed(0, Seq.empty)

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    KingsLynnCornExchangeParser.event(page(path), base + path, base, cinema, today).toSeq

  /** The event paths of the list's pages from `offset` on, a page at a time until the page that ends the list. */
  @tailrec private def listed(offset: Int, found: Seq[String]): Seq[String] = {
    require(offset < KingsLynnCornExchangeClient.MaxPages, s"the what's-on list is still going after ${KingsLynnCornExchangeClient.MaxPages} pages — the site changed")
    val answer = HttpRead.postPage(http, base + KingsLynnCornExchangeClient.ListCall, KingsLynnCornExchangeParser.listRequest(offset), KingsLynnCornExchangeClient.FormType)
    val paths  = found ++ KingsLynnCornExchangeParser.eventPaths(answer)
    if KingsLynnCornExchangeParser.endsList(answer) then paths.distinct else listed(offset + 1, paths)
  }
}

object KingsLynnCornExchangeClient {
  val ListCall = "/umbraco/Surface/EventsSurface/GetFilteredEvents"
  val FormType = "application/x-www-form-urlencoded"
  /** The most pages the list is read for: 21 events a page, so far beyond a year's programme. */
  val MaxPages = 20
}
