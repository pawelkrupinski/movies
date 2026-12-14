package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shape of a Webedia `/_/showtimes/theater-<id>/d-<date>/p-<n>/` page, read apart from the domain:
 *  [[WebediaShowtimesPage]] maps it to films. Lenient as [[WireReads]] says: a missing or oddly typed field is none. */
private[common] object WebediaShowtimesWire {

  final case class Page(totalPages: Option[Int], results: Seq[Result])
  /** One `results[]` element: its film and its version-bucketed screenings (bucket key, screenings), in the body's order. */
  final case class Result(movie: Option[WireMovie], showtimes: Seq[(String, Seq[Screening])])
  final case class WireMovie(
      internalId: Option[SiteFilmId], title: Option[String], originalTitle: Option[String], productionYear: Option[Int], runtime: Option[String],
      genres: Seq[Genre], countries: Seq[Country], credits: Seq[Credit], cast: Seq[CastNode], posterUrl: Option[String],
      synopsisFull: Option[String], releases: Seq[Release])
  final case class Genre(translate: Option[String])
  /** A country as billed: its localised name and its plain one (both trimmed, blank as none). */
  final case class Country(localizedName: Option[String], name: Option[String])
  /** One `credits[]` entry: its position's name and the person's names, as the wire has them. */
  final case class Credit(position: Option[String], firstName: Option[String], lastName: Option[String])
  /** One `cast.nodes[]` entry: its rank and the actor's trimmed names. */
  final case class CastNode(rank: Option[Int], firstName: Option[String], lastName: Option[String])
  final case class Release(certificateCode: Option[String])
  final case class Ticket(urls: Seq[String])
  /** One screening: its start, the booking urls of its tickets (in order) and its tags. */
  final case class Screening(startsAt: Option[String], urls: Seq[String], tags: Seq[String])

  private given Reads[Genre]    = WireReads.trimmedText("translate").map(Genre.apply)
  private given Reads[Country]  = (WireReads.trimmedText("localizedName") and WireReads.trimmedText("name"))(Country.apply)
  private given Reads[Credit]   = (WireReads.lenientAt[String](__ \ "position" \ "name") and
    WireReads.lenientAt[String](__ \ "person" \ "firstName") and WireReads.lenientAt[String](__ \ "person" \ "lastName"))(Credit.apply)
  private given Reads[CastNode] = (WireReads.lenient[Int]("rank") and WireReads.trimmedTextAt(__ \ "actor" \ "firstName") and
    WireReads.trimmedTextAt(__ \ "actor" \ "lastName"))(CastNode.apply)
  private given Reads[Release]  = WireReads.lenientAt[String](__ \ "certificate" \ "code").map(Release.apply)
  private given Reads[Ticket]   = WireReads.lenientSeqOrEmpty[String]("urls").map(Ticket.apply)
  private given Reads[Screening] = (WireReads.lenient[String]("startsAt") and
    WireReads.lenientAt[Seq[Ticket]](__ \ "data" \ "ticketing").map(_.getOrElse(Nil).flatMap(_.urls)) and
    WireReads.lenientSeqOrEmpty[String]("tags"))(Screening.apply)
  /** A bucket's screenings: the array's elements, none for any other value. */
  private val screenings: Reads[Seq[Screening]] = Reads.seq[Screening].orElse(Reads.pure(Nil))

  private given Reads[WireMovie] = (
    WireReads.lenient[Long]("internalId").map(_.map(id => SiteFilmId(id.toString))) and WireReads.trimmedText("title") and WireReads.trimmedText("originalTitle") and
    WireReads.lenientAt[Int](__ \ "data" \ "productionYear") and WireReads.lenient[String]("runtime") and
    WireReads.lenientSeqOrEmpty[Genre]("genres") and WireReads.lenientSeqOrEmpty[Country]("countries") and
    WireReads.lenientSeqOrEmpty[Credit]("credits") and WireReads.seqAtOrEmpty[CastNode](__ \ "cast" \ "nodes") and
    WireReads.trimmedTextAt(__ \ "poster" \ "url") and WireReads.lenient[String]("synopsisFull") and
    WireReads.lenientSeqOrEmpty[Release]("releases"))(WireMovie.apply)
  private given Reads[Result] = (WireReads.lenient[WireMovie]("movie") and
    (__ \ "showtimes").readNullable(using WireReads.entries(using screenings)).orElse(Reads.pure(None)).map(_.getOrElse(Nil)))(Result.apply)
  private given Reads[Page] = (WireReads.lenientAt[Int](__ \ "pagination" \ "totalPages") and WireReads.lenientSeqOrEmpty[Result]("results"))(Page.apply)

  /** The page a response body decodes to. A body that is no JSON throws. */
  def page(body: String): Page = Json.parse(body).as[Page]
}
