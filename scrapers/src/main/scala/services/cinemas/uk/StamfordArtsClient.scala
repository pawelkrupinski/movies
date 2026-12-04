package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Stamford Arts Centre's cinema, read off its own site (`data/uk/roster.json` primary `stamfordArts`,
 * `https://www.stamfordartscentre.com`): the cinema listing (three pages of nine, the infinite scroll's own `?page=N` links
 * followed to the last) and the page of each film or event, which holds EVERY day and time of it and its details
 * ([[StamfordArtsParser]]). A scrape is those few listing pages and one request for each film (about 22), never one per day.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class StamfordArtsClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    paths().flatMap(path => StamfordArtsParser.film(page(path), base + path, cinema, today))

  /** Every film page the listing links, page by page: each page read once, the next one named by its own scroll link (bounded). */
  @scala.annotation.tailrec
  private def paths(next: Option[String] = Some(StamfordArtsClient.Listing), found: Seq[String] = Nil, round: Int = 0): Seq[String] =
    next.filter(_ => round < StamfordArtsClient.MaxPages) match {
      case None       => found.distinct
      case Some(path) =>
        val listing = page(path)
        StamfordArtsParser.requireCards(listing, base)
        paths(StamfordArtsParser.nextPage(listing), found ++ StamfordArtsParser.paths(listing, base), round + 1)
    }
}

object StamfordArtsClient {
  val Listing  = "/whats-on/cinema/"
  val MaxPages = 20
}
