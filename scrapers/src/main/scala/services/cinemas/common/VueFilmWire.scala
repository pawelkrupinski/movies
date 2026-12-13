package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shapes of the Vue Cinemas platform films endpoint (shared with Multikino's trailers), read apart from the
 *  domain: [[VueCinemasPlatformParser]] maps them to `CinemaMovie`s. Lenient as [[WireReads]] says: a missing or oddly
 *  typed field is none, never a failed decode. */
private[cinemas] object VueFilmWire {
  private[cinemas] final case class VueFilmsResponse(result: Seq[VueFilm])
  private[cinemas] final case class VueFilm(
      filmTitle: Option[String], runningTime: Option[Int], genres: Seq[String], originalTitle: Option[String],
      posterImageSrc: Option[String], filmUrl: Option[String], synopsisShort: Option[String], cast: Seq[String],
      director: Seq[String], showingGroups: Seq[VueShowingGroup], bookingCode: Option[String],
      movieXchangeCode: Option[String], firstTrailer: Option[String], certificate: Option[VueCertificate]) {
    def sessions: Seq[VueSession] = showingGroups.flatMap(_.sessions)
    def certificateName: Option[String] = certificate.flatMap(_.name)
  }
  private[cinemas] final case class VueShowingGroup(sessions: Seq[VueSession])
  private[cinemas] final case class VueSession(
      startTime: Option[String], bookingUrl: Option[String], screenName: Option[String], attributes: Seq[VueAttribute])
  private[cinemas] final case class VueAttribute(attributeType: Option[String], value: Option[String], name: Option[String])
  private[cinemas] final case class VueCertificate(name: Option[String])

  private[cinemas] given Reads[VueAttribute]    = (WireReads.lenient[String]("attributeType") and WireReads.lenient[String]("value") and
    WireReads.lenient[String]("name"))(VueAttribute.apply)
  private[cinemas] given Reads[VueSession]      = (WireReads.lenient[String]("startTime") and WireReads.lenient[String]("bookingUrl") and
    WireReads.lenient[String]("screenName") and WireReads.items[VueAttribute]("attributes"))(VueSession.apply)
  private[cinemas] given Reads[VueShowingGroup] = WireReads.items[VueSession]("sessions").map(VueShowingGroup.apply)
  private[cinemas] given Reads[VueCertificate]  = WireReads.lenient[String]("name").map(VueCertificate.apply)
  private[cinemas] given Reads[VueFilm]         = (
    WireReads.trimmedText("filmTitle") and WireReads.lenient[Int]("runningTime") and WireReads.names("genres") and
    WireReads.lenient[String]("originalTitle") and WireReads.lenient[String]("posterImageSrc") and
    WireReads.lenient[String]("filmUrl") and WireReads.lenient[String]("synopsisShort") and
    WireReads.commaItems("cast") and WireReads.commaItems("director") and
    WireReads.items[VueShowingGroup]("showingGroups") and WireReads.lenient[String]("filmId") and
    WireReads.lenient[String]("movieXchangeCode") and WireReads.firstOf[String]("trailers").map(_.filter(_.nonEmpty)) and
    WireReads.lenient[VueCertificate]("certificate"))(VueFilm.apply)
  private[cinemas] given Reads[VueFilmsResponse] = WireReads.items[VueFilm]("result").map(VueFilmsResponse.apply)

  /** The films of a response body's `result`; none for a body of another shape. */
  def films(body: JsValue): Seq[VueFilm] = body.asOpt[VueFilmsResponse].toSeq.flatMap(_.result)

  /** One film object (Multikino's share the platform's trailer shape). */
  def film(js: JsValue): Option[VueFilm] = js.asOpt[VueFilm]
}
