package services.cinemas.uk

import tools.LibraryEquality.given

import java.time.{Instant, LocalDate}

import scala.concurrent.duration.*

import services.cinemas.common.{ListingLedger, ListingPages}
import services.cinemas.uk.BfiCinemasClient.*
import tools.concurrent.ExpiringSnapshot
import tools.{HttpFetch, HttpRead}

/**
 * The BFI cinemas site's whole programme ([[BfiCinemasClient]]), read ONCE for both of its London venues: the list pages and every
 * film page hold BFI Southbank's and the BFI IMAX's performances together, so each venue's scrape in a round takes the venue's
 * share of the programme the first of them read. The parsed programme (a few hundred KB) is held in memory, never the pages
 * (~20 MB) and nothing is written to the database. A programme older than [[Ttl]] or read for another day is read anew by the next
 * scrape to ask (one at a time, the rest answered from the last one meanwhile); a read that fails throws for that scrape, which
 * keeps the venue's last listing. A page that failed in the first venue's read leaves the programme incomplete for the second,
 * which is then not told so: the first venue's scrape reports it, and the next read is within [[Ttl]].
 */
final class BfiProgramme(http: HttpFetch) {
  private val held = new ExpiringSnapshot[(Instant, LocalDate, BfiProgramme.Read)]

  /** The programme as of `at` and `today` (the scrape's one reading of the clock). */
  def read(at: Instant, today: LocalDate)(using ListingLedger): BfiProgramme.Read = {
    held.get(BfiProgramme.isStale(at, today))(Some((at, today, fetch(today)))).map(_._3).getOrElse(throw new IllegalStateException("BFI programme not available"))
  }

  /** Every film card, page by page until one adds no card ([[moreCards]]), then each film's page, a few at a time. Page 1 failing
   *  fails the read; a later one failing ends the walk or drops its film, with the listing marked incomplete. */
  private def fetch(today: LocalDate)(using ListingLedger): BfiProgramme.Read = {
    val cards = newCards(ListingPages.walk(page => parseCards(HttpRead.page(http, listUrl(page))))(moreCards))
    val pages = ListingPages.readMore("bfi-films", cards.map(_.slug), filmUrl, maxConcurrent = FilmPagesAtOnce)(url =>
      FilmPage.ofEach(HttpRead.page(http, url), today)).toMap
    BfiProgramme.Read(cards, Site.values.map(site => site -> pages.map { case (slug, perSite) => slug -> perSite(site) }).toMap)
  }
}

object BfiProgramme {
  /** The cards, and each venue's share of every film page read. */
  final case class Read(cards: Vector[Card], pages: Map[Site, Map[String, FilmPage]])

  /** Whether the held programme (read at an instant, for a day) must be read anew at `at` for `today`. */
  def isStale(at: Instant, today: LocalDate)(held: Option[(Instant, LocalDate, Read)]): Boolean =
    held.forall { case (fetchedAt, day, _) => day != today || fetchedAt.plusMillis(Ttl.toMillis).isBefore(at) }

  /** The round's two scrapes land within minutes of each other. */
  val Ttl: FiniteDuration = 3.minutes
}
