package services.cinemas.common

import java.time.LocalDate

import models.Cinema
import tools.HttpFetch

/** A Flicks market's film pages (`/movie/<slug>/`): one page per film, the same at every venue listing it, read through
 *  `pages` — every venue's [[FlicksClient]] reads through it, and the catalogue registers one per market whatever venue
 *  is on Flicks ([[services.cinemas.CinemaScraperCatalog.pageReaders]]). `today`: the day a re-release's year is read
 *  against ([[ReReleaseBilling]]). */
final class FlicksFilmPages(market: FlicksMarket, pages: HttpFetch, today: => LocalDate) extends PageReader {
  def ownVenue: Option[Cinema] = None
  val detailGroup: String = FlicksClient.detailGroupOf(market)
  private val prefix = s"${market.baseUrl}/movie/"
  override def sharesPage(ref: String): Boolean = ref.startsWith(prefix)
  /** A page Flicks no longer has is a 404, let escape as gone. */
  def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(pages, ref).map(FlicksFilmPage.parse(_, FlicksClient.slugOf(ref), today))
}

object FlicksFilmPages {
  /** A Flicks film page (`/movie/<slug>/`) links the film's Letterboxd and Rotten Tomatoes pages in its ratings block
   *  (about 70% of pages, measured 2026-10-05) — exact ids the identity's catalogue take maps to TMDB. Those links are
   *  not detail fields: the agreement reads them for a cluster nothing else took, apart from the detail read. */
  val CatalogueLinkPages: services.identity.vocabulary.CatalogueLinkPages =
    services.identity.vocabulary.CatalogueLinkPages(FlicksMarket.all.map(_.host).toSet, Set("letterboxd", "rt"))
}
