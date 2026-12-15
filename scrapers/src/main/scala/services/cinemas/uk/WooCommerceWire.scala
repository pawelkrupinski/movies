package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, trimmedText, trimmedTextAt}

/** The wire shapes of a WordPress REST answer from a WooCommerce cinema site: a product (its page, rendered content and featured poster) and a product category.
 *  Every field is optional and every element decodes whatever its JSON type (a value that is no object has no fields), so only a page that is no array fails. The mapping is [[WooCommerceCinemaParser]]'s. */
object WooCommerceWire {

  /** A product, one screening: the page that sells the ticket, its content as HTML and the featured media's source. */
  final case class Product(link: Option[String], content: Option[String], posterUrl: Option[String])

  /** A product category, by the `id` the `?slug=` request found. */
  final case class Category(id: Option[Int])

  given Reads[Product] =
    (trimmedText("link") and trimmedTextAt(__ \ "content" \ "rendered") and trimmedTextAt(__ \ "_embedded" \ "wp:featuredmedia" \ 0 \ "source_url"))(Product.apply)

  given Reads[Category] = lenient[Int]("id").map(Category(_))
}
