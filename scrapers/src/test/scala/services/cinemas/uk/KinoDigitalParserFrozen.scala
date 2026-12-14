package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import models.*
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.TimeValue

/**
 * Pure reading of the three answers behind a Kino Digital venue's site (Kino Rye, Kino Hawkhurst: a Jolojo CMS whose
 * film list is drawn in the browser from its own API, selling through Veezi), captured 2026-12-04:
 *
 *  - `/api/kino/<town>/films`: the venue's film catalogue, every film it ever sold (1,080 at Rye);
 *  - `/api/kino/<town>/sessions`: the venue's sessions. The page lists a session with its `Status` neither "Planned" (not on
 *    sale yet) nor "Closed", so only an "Open" one is read; a session not sold through `WWW` (a members' screening) and one
 *    whose `FilmFormat` is "Not a Film" (a private hire) is no screening of the programme. `PreShowStartTime` is the time the
 *    page prints (the venue's wall clock, no zone);
 *  - `/api/cms/config`: the `veeziSiteTokens` entry, a JSON object of each Kino site's token, which the checkout link needs.
 *
 * The films' `OpeningDate` is the date of the booking, a re-release's included ("It's A Wonderful Life (80th Anniversary 4K)":
 * 2026-12-11), so its year is [[Movie.releaseYearUpperBound]], never `releaseYear`. A film also offers `Producer` and
 * `Screenwriter` people (the model has no field for them), `Content` (the certificate's advisory, null at Rye and Hawkhurst),
 * a distributor and a backdrop image; a session its screen (`ScreenId`, the room) and its audio language.
 */
object KinoDigitalParserFrozen {

  private final case class Slot(film: JsValue, dateTime: LocalDateTime, booking: Option[String], format: List[String], room: Option[String]) extends BookedScreening {
    override def showtime: Showtime = Showtime(dateTime, booking, room, format)
  }

  private val Checkout = "https://ticketing.eu.veezi.com/purchase/"

  /** The site token of `town`, from the CMS config answer. */
  def siteToken(config: String, town: String): String = {
    val entry = (Json.parse(config) \ "resources").as[Seq[JsValue]].find(resource => (resource \ "entry").asOpt[String].contains("veeziSiteTokens"))
      .getOrElse(throw new IllegalArgumentException("no 'veeziSiteTokens' in the Kino config — the CMS changed"))
    (Json.parse((entry \ "value").as[String]) \ town).asOpt[String].filter(_.nonEmpty)
      .getOrElse(throw new IllegalArgumentException(s"no Veezi site token for '$town' in the Kino config"))
  }

  /** The venue's films with their open sessions within the horizon of `today`. */
  def films(filmsAnswer: String, sessionsAnswer: String, token: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val catalogue = Json.parse(filmsAnswer).as[Seq[JsValue]].flatMap(film => text(film \ "Id").map(_ -> film)).toMap
    val slots = for {
      session <- Json.parse(sessionsAnswer).as[Seq[JsValue]]
      if onSale(session)
      start   <- text(session \ "PreShowStartTime").map(LocalDateTime.parse).toSeq
      if ScrapeHorizon.includes(today)(start.toLocalDate)
      id      <- text(session \ "FilmId").toSeq
      film    <- catalogue.get(id).toSeq
    } yield Slot(film, start, (session \ "Id").asOpt[Long].map(id => s"$Checkout$id?siteToken=$token"), formatOf(session), (session \ "ScreenId").asOpt[Int].map(id => s"Screen $id"))
    SlotsToMovies.fold(slots, slot => text(slot.film \ "Id").getOrElse(""), _.showtime)((_, group, showtimes) => movie(group.first.film, showtimes, cinema))
  }

  private def onSale(session: JsValue): Boolean =
    text(session \ "Status").contains("Open") &&
      (session \ "SalesVia").asOpt[Seq[String]].exists(_.contains("WWW")) &&
      !text(session \ "FilmFormat").contains("Not a Film")

  /** The session's 3D flag and, off English, its audio language. */
  private def formatOf(session: JsValue): List[String] =
    (if (text(session \ "FilmFormat").exists(_.contains("3D"))) List("3D") else Nil) ++ text(session \ "AudioLanguage").filterNot(_ == "English")

  private def movie(film: JsValue, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val people = (film \ "People").asOpt[Seq[JsValue]].getOrElse(Nil)
    def named(role: String): Seq[String] = people.filter(person => text(person \ "Role").contains(role)).flatMap(person =>
      Seq(text(person \ "FirstName"), text(person \ "LastName")).flatten match { case Seq() => None; case parts => Some(parts.mkString(" ")) })
    CinemaMovie(
      movie      = Movie(
        title          = text(film \ "Title").getOrElse(""),
        runtimeMinutes = (film \ "Duration").asOpt[Int].filter(_ > 0),
        genres         = text(film \ "Genre").filterNot(_ == "Unknown").toSeq.flatMap(ScraperParse.commaItems),
        releaseYearUpperBound = text(film \ "OpeningDate").flatMap(date => TimeValue.of(LocalDate.parse(date.take(10)).getYear))),
      cinema     = cinema,
      posterUrl  = text(film \ "FilmPosterUrl"),
      synopsis   = text(film \ "Synopsis"),
      cast       = named("Actor"),
      director   = named("Director"),
      showtimes  = showtimes,
      trailerUrl = text(film \ "FilmTrailerUrl"),
      ageRating  = text(film \ "Rating").flatMap(AgeRating.normalize))
  }

  private def text(path: JsLookupResult): Option[String] = path.asOpt[String].map(_.trim).filter(_.nonEmpty)
}
