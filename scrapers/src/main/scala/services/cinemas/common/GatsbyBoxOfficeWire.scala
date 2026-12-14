package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shapes of the Webedia "box office" Gatsby platform's three answers (the venue's schedule, the chain's film catalogue
 *  and the `movies?ids=` details), read apart from the domain: [[GatsbyBoxOfficeParser]] maps them to `CinemaMovie`s. Lenient as
 *  [[WireReads]] says: a missing or oddly typed field is none, never a failed decode. */
private[common] object GatsbyBoxOfficeWire {

  /** One provider of a session's `data.ticketing[]`. */
  final case class Provider(provider: Option[String], urls: Seq[String])
  /** One screening; `startsAt` is the venue's wall clock, `ticketing` its booking links. */
  final case class Session(isExpired: Boolean, startsAt: Option[String], tags: Seq[String], room: Option[String], ticketing: Seq[Provider])
  /** One film's schedule: its date blocks (date key, sessions), in the body's order. */
  final case class FilmSchedule(filmId: SiteFilmId, dates: Seq[(String, Seq[Session])])
  /** A venue's schedule answer: its films. */
  final case class VenueSchedule(films: Seq[FilmSchedule])
  /** The catalogue answer: its `data.allMovie.nodes` list, none when it holds no such list. */
  final case class Catalogue(nodes: Option[Seq[CatalogueNode]])
  /** One `data.allMovie.nodes[]` entry of the catalogue. */
  final case class CatalogueNode(id: Option[String], title: Option[String], originalTitle: Option[String], poster: Option[String],
                                 path: Option[String], genres: Option[String], trailers: Seq[String])
  /** One film of a `movies?ids=` answer. */
  final case class DetailsNode(id: Option[String], direction: Seq[String], coDirection: Seq[String], casting: Seq[String],
                               runtime: Option[Int], synopsis: Option[String], certificate: Option[String], release: Option[String])

  private given Reads[Provider] = (WireReads.lenient[String]("provider") and WireReads.lenientSeqOrEmpty[String]("urls"))(Provider.apply)
  private given Reads[Session]  = (
    WireReads.lenient[Boolean]("isExpired").map(_.getOrElse(false)) and WireReads.lenient[String]("startsAt") and
    WireReads.lenientSeqOrEmpty[String]("tags") and WireReads.trimmedTextAt(__ \ "screen" \ "name") and
    WireReads.lenientAt[Seq[Provider]](__ \ "data" \ "ticketing").map(_.getOrElse(Nil)))(Session.apply)
  /** A date's sessions: the array's elements, none for any other value. */
  private val sessions: Reads[Seq[Session]] = Reads.seq[Session].orElse(Reads.pure(Nil))
  /** A film's date blocks: the object's entries, none for any other value. */
  private val dates: Reads[Seq[(String, Seq[Session])]] = WireReads.entries(using sessions).orElse(Reads.pure(Nil))

  private given Reads[CatalogueNode] = (
    WireReads.trimmedText("id") and WireReads.trimmedText("title") and WireReads.trimmedText("originalTitle") and
    WireReads.trimmedText("poster") and WireReads.trimmedText("path") and WireReads.lenient[String]("genres") and
    WireReads.lenientAt[Seq[String]](__ \ "trailer" \ "youtube").map(_.getOrElse(Nil)))(CatalogueNode.apply)
  private given Reads[DetailsNode] = (
    WireReads.trimmedText("id") and WireReads.lenientSeqOrEmpty[String]("direction") and WireReads.lenientSeqOrEmpty[String]("coDirection") and
    WireReads.lenientSeqOrEmpty[String]("casting") and WireReads.lenient[Int]("runtime") and WireReads.trimmedText("synopsis") and
    WireReads.lenient[String]("certificate") and WireReads.lenient[String]("release"))(DetailsNode.apply)

  private given Reads[Catalogue] = WireReads.lenientAt[Seq[CatalogueNode]](__ \ "data" \ "allMovie" \ "nodes").map(Catalogue.apply)

  /** The films a venue's schedule lists, in the body's order; none when the venue has no `schedule` object. A body that is no JSON throws. */
  def schedule(body: String, theaterId: BoxOfficeTheaterId): Seq[FilmSchedule] = {
    val venue = (__ \ theaterId.value \ "schedule").readNullable(using WireReads.entries(using dates)).orElse(Reads.pure(None))
      .map(films => VenueSchedule(films.getOrElse(Nil).map((id, byDate) => FilmSchedule(SiteFilmId(id), byDate))))
    Json.parse(body).as[VenueSchedule](using venue).films
  }

  /** The catalogue's nodes; none when the answer has no `data.allMovie.nodes` list. A body that is no JSON throws. */
  def catalogue(body: String): Option[Seq[CatalogueNode]] = Json.parse(body).as[Catalogue].nodes

  /** The films of a `movies?ids=` answer; none for a body that is no JSON or no array. */
  def details(body: String): Seq[DetailsNode] = ScraperParse.json(body).flatMap(_.asOpt[Seq[DetailsNode]]).getOrElse(Nil)
}
