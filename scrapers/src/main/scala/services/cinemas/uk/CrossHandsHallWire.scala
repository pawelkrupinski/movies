package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, seqAtOrEmpty}

/** The wire shapes of the Cross Hands Hall films shop (a Squarespace Commerce store's `?format=json` collection): a product with its poster, page, excerpt and variants, each variant's `Date and Time`.
 *  Every field is optional; the mapping is [[CrossHandsHallParser]]'s. */
object CrossHandsHallWire {

  /** A seat variant: the day and time said in words. */
  final case class Variant(dateAndTime: Option[String])

  /** A product of the shop: a JSON object. */
  final case class Item(title: Option[String], excerpt: Option[String], fullUrl: Option[String], assetUrl: Option[String], variants: Seq[Variant])

  /** The collection: its products (none when `items` is no array of objects) and whether it says a next page exists. */
  final case class Shop(items: Option[Seq[Item]], hasNextPage: Boolean)

  given Reads[Variant] = lenientAt[String](__ \ "attributes" \ "Date and Time").map(Variant(_))

  given Reads[Item] = Reads.JsObjectReads.andThen(
    (lenient[String]("title") and lenient[String]("excerpt") and lenient[String]("fullUrl") and lenient[String]("assetUrl") and seqAtOrEmpty[Variant](__ \ "structuredContent" \ "variants"))(Item.apply))

  given Reads[Shop] = (lenient[Seq[Item]]("items") and lenientAt[Boolean](__ \ "pagination" \ "nextPage").map(_.contains(true)))(Shop.apply)
}
