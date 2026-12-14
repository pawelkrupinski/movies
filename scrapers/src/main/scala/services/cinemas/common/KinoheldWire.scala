package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shape of kinoheld's `programShows` GraphQL answer, read apart from the domain: [[KinoheldClient]] maps it to shows.
 *  Lenient as [[WireReads]] says: a missing or oddly typed field is none, never a failed decode. */
private[common] object KinoheldWire {

  /** The answer's `data.programShows` object: its `data` list (none when it is no array) and its paginator's `hasMorePages`. */
  final case class Program(shows: Option[Seq[WireShow]], hasMorePages: Boolean)
  final case class WireShow(
      name: Option[String], beginning: Option[String], deeplink: Option[String], urlSlug: Option[String], room: Option[String],
      flags: Seq[Flag], subtitleLanguage: Option[String], cityUrlSlug: Option[String], cinemaUrlSlug: Option[String], movie: Option[WireMovie])
  final case class Flag(category: Option[String], code: Option[String])
  /** A `{name}` entry (a country, genre, director, actor): its trimmed name. */
  final case class Named(name: Option[String])
  final case class WireMovie(
      id: Option[String], title: Option[String], titleOriginal: Option[String], urlSlug: Option[String], duration: Option[Int],
      productionYear: Option[String], description: Option[String], minimumAge: Option[Int], productionCountries: Seq[Named],
      genres: Seq[Named], directors: Seq[Named], actors: Seq[Named], posterUrl: Option[String], trailers: Seq[Trailer])
  final case class Trailer(url: Option[String])

  private given Reads[Flag]  = (WireReads.lenient[String]("category") and WireReads.lenient[String]("code"))(Flag.apply)
  private given Reads[Trailer] = WireReads.trimmedText("url").map(Trailer.apply)
  private given Reads[Named] = WireReads.trimmedText("name").map(Named.apply)
  private given Reads[WireMovie] = (
    WireReads.lenient[String]("id") and WireReads.trimmedText("title") and WireReads.trimmedText("titleOriginal") and
    WireReads.trimmedText("urlSlug") and WireReads.lenient[Int]("duration") and WireReads.trimmedText("productionYear") and
    WireReads.trimmedText("description") and WireReads.lenientAt[Int](__ \ "contentRating" \ "minimumAge") and
    WireReads.lenientSeqOrEmpty[Named]("productionCountries") and WireReads.lenientSeqOrEmpty[Named]("genres") and
    WireReads.lenientSeqOrEmpty[Named]("directors") and WireReads.lenientSeqOrEmpty[Named]("actors") and
    WireReads.trimmedTextAt(__ \ "thumbnailImage" \ "url") and
    WireReads.lenientSeqOrEmpty[Trailer]("trailers"))(WireMovie.apply)
  private given Reads[WireShow] = (
    WireReads.lenient[String]("name") and WireReads.lenient[String]("beginning") and WireReads.trimmedText("deeplink") and
    WireReads.trimmedText("urlSlug") and WireReads.trimmedTextAt(__ \ "auditorium" \ "name") and WireReads.lenientSeqOrEmpty[Flag]("flags") and
    WireReads.trimmedTextAt(__ \ "subtitleLanguage" \ "isocode") and WireReads.trimmedTextAt(__ \ "cinema" \ "city" \ "urlSlug") and
    WireReads.trimmedTextAt(__ \ "cinema" \ "urlSlug") and WireReads.lenient[WireMovie]("movie"))(WireShow.apply)
  private given Reads[Program] = (WireReads.lenient[Seq[WireShow]]("data") and
    WireReads.lenientAt[Boolean](__ \ "paginatorInfo" \ "hasMorePages").map(_.getOrElse(false)))(Program.apply)

  /** The answer: its `data.programShows` object, none when that is no object. */
  final case class Answer(program: Option[Program])
  private given Reads[Answer] =
    (__ \ "data" \ "programShows").readNullable(using Reads.JsObjectReads.andThen(summon[Reads[Program]])).orElse(Reads.pure(None)).map(Answer.apply)

  /** The answer's programme; none when `data.programShows` is no object. A body that is no JSON throws. */
  def program(body: String): Option[Program] = Json.parse(body).as[Answer].program
}
