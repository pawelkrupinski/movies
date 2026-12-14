package services.enrichment

import _root_.tools.WireReads.{lenient, lenientAt, lenientSeq, lenientSeqField}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The shapes of the Wikidata Action API and SPARQL answers, as the wire sends them: every field optional (an absent,
 *  null or mistyped one is unknown, see [[tools.WireReads]]). [[WikidataClient]] maps them to its values. */
object WikidataWire {

  /** The claim properties the client reads; an entity's other (many, large) claims are never decoded. */
  val Properties: Seq[String] = Seq("P31", "P57", "P297", "P345", "P495", "P577", "P1258", "P1476", "P1712", "P2047", "P4947", "P5032")

  /** A claim's `mainsnak.datavalue.value`, read as whatever the client asks of it: a plain string (an external id), an
   *  item reference (`id`), a monolingual text (`text`), a time (`time`) or a quantity (`amount`). */
  final case class Value(string: Option[String], id: Option[String], text: Option[String], time: Option[String], amount: Option[String])
  /** One claim; `value` is `None` when it has no `mainsnak.datavalue.value` (a JSON null value is still one). */
  final case class Claim(value: Option[Value])
  /** An entity's claims by property, for the [[Properties]] it states as an array. */
  final case class Claims(byProperty: Map[String, Seq[Claim]])
  /** `{"value": …}`: a label or an alias. */
  final case class Label(value: Option[String])
  /** A `wbgetentities` entity: its English label, its labels and aliases by language (`None` unless all objects) and claims. */
  final case class Entity(englishLabel: Option[String], labels: Option[Map[String, Label]], aliases: Option[Map[String, Seq[Label]]], claims: Claims)
  /** A `wbgetentities` answer; `entities` is `None` unless it is an object. */
  final case class Entities(entities: Option[Map[String, Entity]])

  /** A `list=search` hit and answer; `search` is `None` unless it is an array. */
  final case class SearchHit(title: Option[String])
  final case class SearchBlock(search: Option[Seq[SearchHit]])
  final case class Search(query: Option[SearchBlock])

  /** A `wbsearchentities` hit and answer; `search` is `None` unless it is an array of objects. */
  final case class Found(id: Option[String], label: Option[String])
  final case class Finds(search: Option[Seq[Found]])

  /** A SPARQL binding's `value`, one row of its `results.bindings` (objects only) and the answer. */
  final case class Binding(value: Option[String])
  final case class Row(value: Option[Binding], item: Option[Binding], property: Option[Binding], tmdb: Option[Binding], imdb: Option[Binding])
  final case class Results(bindings: Option[Seq[Row]])
  final case class Sparql(results: Option[Results])

  /** `reads` for a JSON object only: any other value fails, as the old reads of `JsObject` elements did. */
  private def objectOnly[A](reads: Reads[A]): Reads[A] = Reads.JsObjectReads.andThen(reads)

  given Reads[Value] = (Reads.of[String].map(Option(_)).orElse(Reads.pure(None)) and lenient[String]("id") and lenient[String]("text") and
    lenient[String]("time") and lenient[String]("amount"))(Value.apply)
  given Reads[Claim] = Reads(js => JsSuccess(Claim((__ \ "mainsnak" \ "datavalue" \ "value").asSingleJson(js).asOpt[Value])))
  given Reads[Claims] = Reads(js => JsSuccess(Claims(Properties.flatMap(p => (__ \ p).asSingleJson(js).asOpt(using lenientSeq[Claim]).map(p -> _)).toMap)))
  given Reads[Label] = objectOnly(lenient[String]("value").map(Label.apply))
  given Reads[Entity] = (lenientAt[String](__ \ "labels" \ "en" \ "value") and lenient[Map[String, Label]]("labels") and
    lenient[Map[String, Seq[Label]]]("aliases") and lenient[Claims]("claims").map(_.getOrElse(Claims(Map.empty))))(Entity.apply)
  given Reads[Entities] = lenient[Map[String, Entity]]("entities").map(Entities.apply)

  given Reads[SearchHit]   = lenient[String]("title").map(SearchHit.apply)
  given Reads[SearchBlock] = lenientSeqField[SearchHit]("search").map(SearchBlock.apply)
  given Reads[Search]      = lenient[SearchBlock]("query").map(Search.apply)
  given Reads[Found]       = objectOnly((lenient[String]("id") and lenient[String]("label"))(Found.apply))
  given Reads[Finds]       = lenient[Seq[Found]]("search").map(Finds.apply)
  given Reads[Binding]     = lenient[String]("value").map(Binding.apply)
  given Reads[Row]         = objectOnly((lenient[Binding]("value") and lenient[Binding]("item") and lenient[Binding]("property") and
    lenient[Binding]("tmdb") and lenient[Binding]("imdb"))(Row.apply))
  given Reads[Results]     = lenient[Seq[Row]]("bindings").map(Results.apply)
  given Reads[Sparql]      = lenient[Results]("results").map(Sparql.apply)
}
