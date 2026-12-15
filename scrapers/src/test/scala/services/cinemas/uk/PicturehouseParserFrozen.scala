package services.cinemas.uk

import java.time.LocalDateTime

import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, SiteScreeningId}
import tools.TimeValue
import services.cinemas.uk.PicturehouseParser.{ScheduledFilm, Session}

/** The hand-lookup reading of the schedule, frozen for the equivalence proof. Delete with its spec once landed. */
object PicturehouseParserFrozen {

  def parse(json: String): Seq[ScheduledFilm] = {
    val root = Json.parse(json)
    require((root \ "response").asOpt[String].contains("success"), s"Picturehouse answered ${(root \ "response").asOpt[String]}")
    (root \ "movies").asOpt[Seq[JsValue]].getOrElse(Seq.empty).flatMap(film)
  }

  private def film(json: JsValue): Option[ScheduledFilm] =
    for {
      id    <- (json \ "ScheduledFilmId").asOpt[String]
      title <- (json \ "Title").asOpt[String].map(_.trim).filter(_.nonEmpty)
    } yield ScheduledFilm(
      id         = SiteFilmId(id),
      title      = title,
      posterUrl  = nonEmpty(json \ "image_url"),
      trailerUrl = nonEmpty(json \ "TrailerUrl"),
      sessions   = (json \ "show_times").asOpt[Seq[JsValue]].getOrElse(Seq.empty).flatMap(session)
    )

  private def session(json: JsValue): Option[Session] =
    for {
      cinemaId <- (json \ "CinemaId").asOpt[String]
      id       <- (json \ "SessionId").asOpt[String]
      when     <- (json \ "Showtime").asOpt[String].flatMap(s => TimeValue.of(LocalDateTime.parse(s)))
    } yield Session(PicturehouseCinemaId(cinemaId), SiteScreeningId(id), when, nonEmpty(json \ "ScreenName"), PicturehouseParser.formatOf((json \ "SessionAttributesNames").asOpt[Seq[String]].getOrElse(Seq.empty)))

  private def nonEmpty(path: JsLookupResult): Option[String] = path.asOpt[String].map(_.trim).filter(_.nonEmpty)
}
