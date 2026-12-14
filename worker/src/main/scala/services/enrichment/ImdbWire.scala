package services.enrichment

import _root_.tools.WireReads.{lenient, lenientObject, lenientSeqField, lenientSeqOrEmpty, present}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The shapes of IMDb's GraphQL answers and suggestion endpoint, as the wire sends them: every field optional (an absent,
 *  null or mistyped one is unknown, see [[tools.WireReads]]). [[ImdbClient]] and [[ImdbSearch]] map them to their values. */
object ImdbWire {

  /** `{"text": …}`: a title's display text. */
  final case class Text(text: Option[String])
  /** `{"year": …}`. */
  final case class Year(year: Option[Int])
  /** `{"seconds": …}`: a running time. */
  final case class Runtime(seconds: Option[Int])
  /** `{"url": …}`: an image. */
  final case class Image(url: Option[String])
  /** `{"id": …}`: a category or a title type. */
  final case class Ref(id: Option[String])
  /** `ratingsSummary`: the rating (a JSON number only) and its vote count. */
  final case class Rating(aggregateRating: Option[Double], voteCount: Option[Int])
  /** One country of origin: its name (`text`) or its ISO code (`id`), by what the query asked. */
  final case class Country(text: Option[String], id: Option[String])
  final case class Countries(countries: Option[Seq[Country]])
  /** One credited person: `name.nameText.text`. */
  final case class Credit(name: Option[Name])
  final case class Name(nameText: Option[Text])
  /** A `principalCredits` block: the credits under one category ("director", "cast"). */
  final case class CreditGroup(category: Option[Ref], credits: Seq[Credit])
  /** One `akas` edge: the alternative title it carries. */
  final case class Aka(node: Option[Text])
  final case class Akas(edges: Option[Seq[Aka]])

  /** `data.title`: everything the details, rating, titles and identity-record queries ask of a title. */
  final case class Title(titleText: Option[Text], originalTitleText: Option[Text], releaseYear: Option[Year], runtime: Option[Runtime],
                         ratingsSummary: Option[Rating], countriesOfOrigin: Option[Countries], primaryImage: Option[Image],
                         principalCredits: Option[Seq[CreditGroup]], akas: Option[Akas])
  /** `data`: a title is `None` when the answer carries none (an object only). */
  final case class Data(title: Option[Title])
  /** A GraphQL answer: `data` is `None` unless it is an object. */
  final case class Answer(data: Option[Data])

  /** One entry of the suggestion endpoint's `d` array: a title (`tt…`) or a person (`nm…`). */
  final case class Entry(id: Option[String], qid: Option[String], title: Option[String], year: Option[Int], rank: Option[Int], role: Option[String])
  /** The suggestion endpoint's answer; `d` is `None` unless it is an array. */
  final case class Suggestions(d: Option[Seq[Entry]])

  /** A GraphQL answer's `data` as it stands (a JSON null kept): whether the answer carries GraphQL data at all. */
  final case class Envelope(data: Option[JsValue])

  /** A GraphQL answer read both ways, as the identity store's normalizer needs it: whether it carries GraphQL data at all
   *  ([[Envelope]]) and what it says ([[Answer]]). */
  final case class Reply(envelope: Envelope, answer: Answer)

  /** A GraphQL request body: `variables.id`. */
  final case class Asked(variables: Option[Variables])
  final case class Variables(id: Option[String])

  given Reads[Text]    = lenient[String]("text").map(Text.apply)
  given Reads[Year]    = lenient[Int]("year").map(Year.apply)
  given Reads[Runtime] = lenient[Int]("seconds").map(Runtime.apply)
  given Reads[Image]   = lenient[String]("url").map(Image.apply)
  given Reads[Ref]     = lenient[String]("id").map(Ref.apply)
  given Reads[Rating]  = (lenient[Double]("aggregateRating") and lenient[Int]("voteCount"))(Rating.apply)
  given Reads[Country] = (lenient[String]("text") and lenient[String]("id"))(Country.apply)
  given Reads[Countries] = lenientSeqField[Country]("countries").map(Countries.apply)
  given Reads[Name]    = lenient[Text]("nameText").map(Name.apply)
  given Reads[Credit]  = lenient[Name]("name").map(Credit.apply)
  given Reads[CreditGroup] = (lenient[Ref]("category") and lenientSeqOrEmpty[Credit]("credits"))(CreditGroup.apply)
  given Reads[Aka]     = lenient[Text]("node").map(Aka.apply)
  given Reads[Akas]    = lenientSeqField[Aka]("edges").map(Akas.apply)
  given Reads[Title]   = (lenient[Text]("titleText") and lenient[Text]("originalTitleText") and lenient[Year]("releaseYear") and
    lenient[Runtime]("runtime") and lenient[Rating]("ratingsSummary") and lenient[Countries]("countriesOfOrigin") and
    lenient[Image]("primaryImage") and lenientSeqField[CreditGroup]("principalCredits") and lenient[Akas]("akas"))(Title.apply)
  given Reads[Data]    = lenientObject[Title]("title").map(Data.apply)
  given Reads[Envelope] = present("data").map(Envelope.apply)
  given Reads[Answer]  = lenientObject[Data]("data").map(Answer.apply)
  given Reads[Reply]   = Reads(js => for { envelope <- js.validate[Envelope]; answer <- js.validate[Answer] } yield Reply(envelope, answer))
  given Reads[Entry]   = (lenient[String]("id") and lenient[String]("qid") and lenient[String]("l") and lenient[Int]("y") and
    lenient[Int]("rank") and lenient[String]("s"))(Entry.apply)
  given Reads[Suggestions] = lenientSeqField[Entry]("d").map(Suggestions.apply)
  given Reads[Variables] = lenient[String]("id").map(Variables.apply)
  given Reads[Asked]   = lenient[Variables]("variables").map(Asked.apply)

  /** The title an answer carries; an empty one when it carries none, so every reading of it is "unknown". */
  def titleOf(answer: Answer): Title =
    answer.data.flatMap(_.title).getOrElse(Title(None, None, None, None, None, None, None, None, None))
}
