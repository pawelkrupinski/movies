package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{ChunkedCinemaScraper, ListingLedger, SlotsToMovies}
import tools.{HttpFetch, HttpRead}

/**
 * Mareel, Lerwick (Shetland), read off Shetland Arts' box office (`data/uk/roster.json` primary `mareelLerwick`,
 * `https://tickets.shetlandarts.org`): a Monad ticketing site whose Vue app gets its data from the server, which the plain requests
 * reach too ([[MareelLerwickParser]]). The Film category's page names its folder, the list call the app makes (a JSON POST, no
 * session) names every film under it, and a film's page embeds every screening on sale. So the programme is those two requests and one
 * request per film page, never one per day; the scrape is CHUNKED, the list the plan and each film page a chunk of its own, each
 * reading the clock once for the day its screenings are cut from.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class MareelLerwickClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteReads(source, origin) with ChunkedCinemaScraper {

  val cinema: Cinema = venue

  def planChunks()(using ListingLedger): Seq[String] = {
    val folderId = MareelLerwickParser.filmFolderId(page(MareelLerwickClient.FilmCategory))
    MareelLerwickParser.filmPaths(HttpRead.postPage(http, base + MareelLerwickClient.ListCall, MareelLerwickParser.listRequest(folderId)))
  }

  def fetchChunk(path: String)(using ListingLedger): Seq[CinemaMovie] =
    MareelLerwickParser.film(page(path), base + path, base, cinema, LocalDate.ofInstant(clock(), TimeZones.UnitedKingdom)).toSeq

  /** One film per title. */
  override def reduceChunks(chunks: Map[String, Seq[CinemaMovie]]): Seq[CinemaMovie] =
    SlotsToMovies.mergeMovies(chunks.toSeq.sortBy(_._1).flatMap(_._2), _.movie.title)
}

object MareelLerwickClient {
  val FilmCategory = "/sales/categories/film"
  val ListCall     = "/sales/Ajax/Ajax.svc/FolderGetChildrenPaged"
}
