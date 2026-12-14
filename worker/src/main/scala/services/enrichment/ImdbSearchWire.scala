package services.enrichment

import _root_.tools.WireReads.{lenient, lenientObject, lenientSeqField}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The shapes of IMDb's GraphQL search answers (`mainSearch`, a person's `credits`), as the wire sends them: every field
 *  optional (see [[tools.WireReads]]). [[ImdbSearch]] maps them to its values. */
object ImdbSearchWire {

  /** A GraphQL answer's `data`, an object or `None`. */
  final case class Envelope(data: Option[Data])

  /** What `mainSearch` lists: a title (`id`, `titleText`, `releaseYear`, `titleType`) or a person (`id`). */
  final case class Entity(id: Option[String], titleText: Option[ImdbWire.Text], releaseYear: Option[ImdbWire.Year], titleType: Option[ImdbWire.Ref])
  final case class Node(entity: Option[Entity])
  final case class Edge(node: Option[Node])
  final case class MainSearch(edges: Option[Seq[Edge]])

  /** One title a person is credited on. */
  final case class CreditedTitle(id: Option[String], titleType: Option[ImdbWire.Ref])
  final case class CreditNode(title: Option[CreditedTitle])
  final case class CreditEdge(node: Option[CreditNode])
  final case class Credits(edges: Option[Seq[CreditEdge]])
  final case class Person(credits: Option[Credits])

  /** A search answer's `data`: `mainSearch` is `None` unless it is an object. */
  final case class Data(mainSearch: Option[MainSearch], name: Option[Person])

  import ImdbWire.given

  
  given Reads[Entity]       = (lenient[String]("id") and lenient[ImdbWire.Text]("titleText") and lenient[ImdbWire.Year]("releaseYear") and
    lenient[ImdbWire.Ref]("titleType"))(Entity.apply)
  given Reads[Node]         = lenient[Entity]("entity").map(Node.apply)
  given Reads[Edge]         = lenient[Node]("node").map(Edge.apply)
  given Reads[MainSearch]   = lenientSeqField[Edge]("edges").map(MainSearch.apply)
  given Reads[CreditedTitle] = (lenient[String]("id") and lenient[ImdbWire.Ref]("titleType"))(CreditedTitle.apply)
  given Reads[CreditNode]   = lenient[CreditedTitle]("title").map(CreditNode.apply)
  given Reads[CreditEdge]   = lenient[CreditNode]("node").map(CreditEdge.apply)
  given Reads[Credits]      = lenientSeqField[CreditEdge]("edges").map(Credits.apply)
  given Reads[Person]       = lenient[Credits]("credits").map(Person.apply)
  given Reads[Data]         = (lenientObject[MainSearch]("mainSearch") and lenient[Person]("name"))(Data.apply)
  given Reads[Envelope]     = lenientObject[Data]("data").map(Envelope.apply)
}
