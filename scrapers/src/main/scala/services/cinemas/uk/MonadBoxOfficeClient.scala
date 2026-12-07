package services.cinemas.uk

import java.time.Instant

import models.*
import services.cinemas.common.ListingLedger
import tools.{HttpFetch, HttpRead}

/**
 * A venue's box office on Monad's ticketing software (`data/uk/roster.json` primary `monadBoxOffice`: Mareel, Lerwick on
 * `tickets.shetlandarts.org`, Haslemere Hall on `www.haslemerehall.co.uk`): a Vue app that gets its data from the server, which the
 * plain requests reach too ([[MonadBoxOfficeParser]]). The film category's page (`category`, a path) names its folder, the list call
 * the app makes (a JSON POST, no session) names every film under it, and a film's page embeds every screening on sale. So the programme is those two requests and one
 * request per film page, never one per day; the scrape is CHUNKED, the list the plan and each film page a chunk of its own, each
 * reading the clock once for the day its screenings are cut from.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class MonadBoxOfficeClient(
  source:   HttpFetch,
  origin:   String,
  category: String,
  venue:    Cinema,
  clock:    () => Instant
) extends OriginChunkedClient(source, origin, venue, clock) {

  def planChunks()(using ListingLedger): Seq[String] = {
    val folderId = MonadBoxOfficeParser.filmFolderId(page(category))
    MonadBoxOfficeParser.filmPaths(category, HttpRead.postPage(http, base + MonadBoxOfficeClient.ListCall, MonadBoxOfficeParser.listRequest(folderId)))
  }

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    MonadBoxOfficeParser.film(page(path), base + path, base, cinema, today).toSeq
}

object MonadBoxOfficeClient {
  val ListCall = "/sales/Ajax/Ajax.svc/FolderGetChildrenPaged"
}
