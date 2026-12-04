package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Leigh Film Factory, read off its own site (`data/uk/roster.json` primary `leighFilmFactory`,
 * `https://www.leighfilmfactory.com`): the box office lists every film with EVERY day and time on sale (two pages of eight,
 * the second named by the first's own "next page" link), and a film's `film.php` page holds its credits, genres, running
 * time, year and synopsis ([[LeighFilmFactoryParser]]). A scrape is those listing pages and one request for each film (about
 * 15), never one per day. Booking links point at TicketSource, which is kept as the booking URL and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class LeighFilmFactoryClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    cards(today).map(card => LeighFilmFactoryParser.withDetail(card, card.detailUrl.map(url => page(url.stripPrefix(base))), cinema))

  /** Every listing page's cards, page by page: each page read once, the next one named by its own link (bounded). */
  private def cards(today: LocalDate): Seq[LeighFilmFactoryParser.Card] =
    listings.flatMap(LeighFilmFactoryParser.cards(_, base, today))

  private def listings: Seq[String] = LazyList.unfold((Option(LeighFilmFactoryClient.BoxOffice), 0))(readNext).toList

  private def readNext(state: (Option[String], Int)): Option[(String, (Option[String], Int))] =
    state._1.filter(_ => state._2 < LeighFilmFactoryClient.MaxPages).map(path => nextOf(page(path), state._2))

  private def nextOf(listing: String, round: Int): (String, (Option[String], Int)) = (listing, (LeighFilmFactoryParser.nextPage(listing), round + 1))
}

object LeighFilmFactoryClient {
  val BoxOffice = "/bo.php?cat=all"
  val MaxPages  = 20
}
