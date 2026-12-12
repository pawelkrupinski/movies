package services.cinemas.pl

import models.Cinema
import services.cinemas.common.{DetailFetchOutcome, FilmDetail, PageReader}
import tools.HttpFetch

/** Biletyna's film pages (`/film/<slug>`): one page per film, the same at each of the platform's ~80 venues, read through
 *  `pages` (the catalogue's shared detail cache over the residential egress) — every venue's [[BiletynaClient]] reads
 *  through it, and the catalogue registers one for the market ([[services.cinemas.PolishScraperCatalog.pageReaders]]). */
final class BiletynaFilmPages(pages: HttpFetch) extends PageReader {
  def ownVenue: Option[Cinema] = None
  val detailGroup: String = BiletynaFilmPages.DetailGroup
  /** Synopsis, poster and trailer only: display facts, nothing the identity resolves a listing by. */
  override def defersTmdbResolution: Boolean = false
  override def sharesPage(ref: String): Boolean = ref.startsWith(BiletynaFilmPages.Prefix)
  /** `ref` is the film page itself; a page the site no longer has is a 404, let escape as gone. */
  def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(pages, ref).map(BiletynaFilmPage.parse)
}

object BiletynaFilmPages {
  val DetailGroup = "biletyna"
  val Prefix      = "https://biletyna.pl/film/"
  /** Inside the `DetailEnrich` refresh window, like every chain's (`CinemaScraperCatalogSpec`). */
  val DetailTtl: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.DurationInt(2).hours
}
