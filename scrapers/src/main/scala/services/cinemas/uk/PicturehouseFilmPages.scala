package services.cinemas.uk

import models.Cinema
import services.cinemas.common.{CinemaScraper, DetailFetchOutcome, FilmDetail, PageReader}
import tools.HttpFetch

/** Picturehouse's film pages (`/movie-details/...`): one page per film, the same at every cinema of the chain, read
 *  through `pages` — every venue's [[PicturehouseClient]] reads through it, and the catalogue registers one whatever venue
 *  is on Picturehouse ([[services.cinemas.CinemaScraperCatalog.pageReaders]]). */
final class PicturehouseFilmPages(pages: HttpFetch) extends PageReader {
  def ownVenue: Option[Cinema] = None
  val detailGroup: String = PicturehouseClient.DetailGroup
  private val prefix = s"${PicturehouseClient.Domain}/movie-details/"
  private val hosts  = CinemaScraper.hostsOf(PicturehouseClient.Domain)
  override def sharesPage(ref: String): Boolean = ref.startsWith(prefix)
  /** `ref` is the film page itself; a page the site no longer has is a 404, let escape as gone. A ref off the chain's own
   *  site (the flicks.co.uk link a listing kept from the retired source) has no detail: an empty one, not a request that
   *  cannot say anything. */
  def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.ownSitePage(pages, ref, hosts)(PicturehouseFilmPage.parse)
}
