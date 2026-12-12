package services.cinemas.pl

import models.Cinema
import services.cinemas.common.{FilmDetail, PageReader}
import tools.HttpFetch

/** Biletyna's film pages (`/film/<slug>`): one page per film, the same at each of the platform's ~80 venues, read through
 *  `pages` (the catalogue's shared detail cache over the residential egress) -- the market-wide reader the catalogue
 *  registers ([[services.cinemas.PolishScraperCatalog.pageReaders]]); every venue's [[BiletynaClient]] reads the same way. */
final class BiletynaFilmPages(pages: HttpFetch) extends PageReader {
  def ownVenue: Option[Cinema] = None
  val detailGroup: String = BiletynaFilmPage.DetailGroup
  /** Synopsis, poster and trailer only: display facts, nothing the identity resolves a listing by. */
  override def defersTmdbResolution: Boolean = false
  override def sharesPage(ref: String): Boolean = ref.startsWith(BiletynaFilmPage.Prefix)
  def fetchFilmDetail(ref: String): Option[FilmDetail] = BiletynaFilmPage.read(pages, ref)
}

object BiletynaFilmPages {
  /** How long the shared detail cache keeps a film page: inside the `DetailEnrich` refresh window, like every chain's
   *  (`CinemaScraperCatalogSpec`). */
  val DetailTtl: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.DurationInt(2).hours
}
