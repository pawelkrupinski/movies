package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * A cinema that sells each screening as a WooCommerce product on its own WordPress site (`data/uk/roster.json` primary
 * `wooCommerceCinema`: North Bay Playhouse, Scarborough): WordPress's public REST API lists the products, one for each
 * screening, with its day, time, certificate, running time and synopsis in the product's text ([[WooCommerceCinemaParser]]).
 * A scrape reads the film category's id by its slug, then that category's products a page at a time (100 a page, bounded: a full last page fails the scrape).
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class WooCommerceCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val category = WooCommerceCinemaParser.categoryId(page(WooCommerceCinemaClient.CategoryRequest))
    WooCommerceCinemaParser.films(products(category), cinema, today)
  }

  private def products(category: Int): Seq[String] = LazyList.unfold(Option(1))(_.map(readPage(category, _))).toList

  /** One page of products, and the next round when this page was full. A full last page means the bound cut the listing: the scrape fails rather than truncate. */
  private def readPage(category: Int, round: Int): (String, Option[Int]) = {
    val body = page(WooCommerceCinemaClient.productsRequest(category, round))
    val full = WooCommerceCinemaParser.size(body) == WooCommerceCinemaClient.PageSize
    require(!(full && round == WooCommerceCinemaClient.MaxPages), s"the listing still has products after ${WooCommerceCinemaClient.MaxPages} pages: raise the bound")
    (body, Some(round + 1).filter(_ => full))
  }
}

object WooCommerceCinemaClient {
  val MaxPages = 5
  val PageSize = 100
  val CategoryRequest = "/wp-json/wp/v2/product_cat?slug=films&_fields=id"

  def productsRequest(category: Int, round: Int): String =
    s"/wp-json/wp/v2/product?per_page=$PageSize&product_cat=$category&page=$round&_embed=wp:featuredmedia&_fields=link,title,content,_links,_embedded"
}
