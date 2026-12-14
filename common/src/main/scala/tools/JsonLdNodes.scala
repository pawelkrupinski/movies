package tools

import org.jsoup.nodes.Element
import play.api.libs.json.{__, JsArray, JsObject, JsValue}

/**
 * A page's schema.org nodes: every object its JSON-LD blocks ([[JsonLdBlocks]]) describe, however a block
 * packs them. JSON-LD lets a block be one node, a top-level array of nodes, or a `{"@context":…,"@graph":[…]}`
 * wrapper (kinomalta.pl and pionier1907.pl publish the last two); [[all]] flattens each, recursively, into
 * one sequence in page order, a wrapper before the nodes of its graph. A block that is not JSON is left out.
 *
 * A node's `@type` may be one string or an array of them ([[types]]): a reader asks [[hasType]] or [[ofType]]
 * and never compares the field itself.
 */
final case class JsonLdNodes(all: Seq[JsObject]) {

  /** The nodes typed `schemaType` (alone or among others), in page order. */
  def ofType(schemaType: String): Seq[JsObject] = all.filter(JsonLdNodes.hasType(_, schemaType))
}

object JsonLdNodes {

  /** One JSON-LD block's JSON, none when the block is not JSON: the raw tree [[nodesOf]] flattens. */
  def block(raw: String): Option[JsValue] = JsonText.decoded[JsValue](raw)

  /** The nodes of a parsed page. */
  def of(page: Element): JsonLdNodes = from(JsonLdBlocks.parsed(page))

  /** The nodes of a raw HTML page, read without building a DOM. */
  def of(html: String): JsonLdNodes = from(JsonLdBlocks.parsed(html))

  /** The nodes of already-parsed blocks. */
  def from(blocks: Seq[JsValue]): JsonLdNodes = JsonLdNodes(blocks.flatMap(nodesOf))

  /** A node's `@type`s: one string or an array of them; none when it has neither. */
  def types(node: JsValue): Seq[String] = {
    val tpe = node \ "@type"
    tpe.asOpt[String].map(Seq(_)).orElse(tpe.asOpt[Seq[String]]).getOrElse(Nil)
  }

  def hasType(node: JsValue, schemaType: String): Boolean = types(node).contains(schemaType)

  /** A node's `aggregateRating.ratingValue` as an Int, published as a number or a string ([[WireReads.numberOrText]]). */
  def aggregateRating(node: JsValue): Option[Int] =
    node.as(using WireReads.lenientAt(__ \ "aggregateRating" \ "ratingValue")(using WireReads.numberOrText))

  private def nodesOf(js: JsValue): Seq[JsObject] = js match {
    case JsArray(items)  => items.toSeq.flatMap(nodesOf)
    case node: JsObject  => node +: (node \ "@graph").asOpt[JsValue].toSeq.flatMap(nodesOf)
    case _               => Nil
  }
}
