package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import models.*
import org.jsoup.parser.Parser
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, ScrapeRuntime, SlotsToMovies}
import tools.TimeValue

/**
 * Pure parser for the "miniguide" script of a Glitterfish cinema site (The Light Cinemas' `<town>.thelight.co.uk`,
 * Parkway Cinemas' `<town>.parkwaycinemas.co.uk`): `/resource/services/miniguide/data.ashx`, the data the site's own
 * film guide draws from, one script per venue with every day the venue has published.
 *
 * {{{
 * var __gfminiguidedata = {"Schedule":[{"ID":15173,"Url":"/the-hunger-games-…","Title":"The Hunger Games: …","Cert":"12A","Runtime":"2h 38m",
 *   "Dates":[{"Key":"20261203","Sessions":[{"BOID":"107711","Display":"18.40","Url":"","FormatDisplay":"2D","Collections":[{"Title":"Audio Description"}]}]}]}],
 *   "Days":[…], …};
 * if(window.gfdx) window.gfdx("MINIGUIDEDATA");
 * }}}
 *
 * The Light prints its sessions straight under a day (`Sessions`, the format on each) and sells them in an overlay
 * (`Url` empty: a screening links to its film's page); Parkway groups a day's sessions by format (`Formats[].Sessions`)
 * and names the ticket page on each (`Url`).
 */
object GlitterfishGuideParserFrozen {

  /** One screening with the film's facts it sits under. */
  private final case class Slot(film: JsValue, dateTime: LocalDateTime, booking: Option[String], format: List[String], boid: Option[String])
      extends BookedScreening

  /** The miniguide script's films; throws on anything else, a changed template being no empty programme. */
  def miniguideFilms(script: String, origin: String): Seq[JsValue] = {
    (data(script) \ "Schedule").asOpt[Seq[JsValue]]
      .getOrElse(throw new IllegalArgumentException(s"requirement failed: no 'Schedule' in the Glitterfish miniguide of $origin — the script changed"))
  }

  /** The miniguide alone. */
  def parse(script: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
    parse(miniguideFilms(script, origin), origin, cinema, today)

  /** Film objects of the miniguide's shape, from any of the site's pages: a screening listed by two of them (same film
   *  page, same BOID, same minute) is one. `origin` is the venue site's, without a trailing slash: it resolves the film pages. */
  def parse(films: Seq[JsValue], origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val slots = for {
      film    <- films
      date    <- (film \ "Dates").asOpt[Seq[JsValue]].getOrElse(Nil)
      day     <- (date \ "Key").asOpt[String].flatMap(key => TimeValue.of(LocalDate.parse(key, java.time.format.DateTimeFormatter.BASIC_ISO_DATE))).toSeq
      if ScrapeHorizon.includes(today)(day)
      (group, session) <- sessionsOf(date)
      start   <- (session \ "Display").asOpt[String].flatMap(time => ScrapeClock.atClock(day, time.replace('.', ':'))).toSeq
    } yield Slot(film, start, bookingOf(session, film, origin), formatsOf(group, session), text(session \ "BOID"))
    val once = slots.distinctBy(slot => (text(slot.film \ "Url"), slot.boid, slot.dateTime, slot.booking))
    SlotsToMovies.fold(once, slot => text(slot.film \ "Title").getOrElse(""), _.showtime)((title, group, showtimes) =>
      movie(title, group.first.film, showtimes, origin, cinema)).filter(_.movie.title.nonEmpty)
  }

  private def data(script: String): JsValue = {
    val from = script.indexOf('{')
    require(from >= 0 && script.contains("__gfminiguidedata"), "not a Glitterfish miniguide script")
    Json.parse(script.substring(from, script.lastIndexOf('}') + 1))
  }

  /** A day's sessions with the format group each sits in (`Null` for the sites that name the format on the session). */
  private def sessionsOf(date: JsValue): Seq[(JsValue, JsValue)] =
    (date \ "Sessions").asOpt[Seq[JsValue]].getOrElse(Nil).map(JsNull -> _) ++
      (date \ "Formats").asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(group => (group \ "Sessions").asOpt[Seq[JsValue]].getOrElse(Nil).map(group -> _))

  /** The venue's ticket page where the site names one, else the film's page, where the overlay books it. */
  private def bookingOf(session: JsValue, film: JsValue, origin: String): Option[String] =
    text(session \ "Url").orElse(filmUrl(film, origin))

  private def filmUrl(film: JsValue, origin: String): Option[String] = text(film \ "Url").map(path => origin + path)

  private def movie(title: String, film: JsValue, showtimes: Seq[Showtime], origin: String, cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = text(film \ "Runtime").flatMap(ScrapeRuntime.hoursMinutesRuntime)),
      cinema    = cinema,
      filmUrl   = filmUrl(film, origin),
      showtimes = showtimes,
      ageRating = text(film \ "Cert").flatMap(AgeRating.normalize)
    )

  /** A string field, its entities decoded ("Bing&#39;s Christmas"), trimmed and non-empty. */
  private def text(path: JsLookupResult): Option[String] =
    path.asOpt[String].map(raw => Parser.unescapeEntities(raw, false).trim).filter(_.nonEmpty)

  /** A screening's tags: the screen format (2D, 3D, IMAX: the session's `FormatDisplay`, or its group's `Format`) and the
   *  accessibility collections `ScreeningTokens` keeps. The sites' own strands (Silver Screen, Toddler Time, Relaxed,
   *  Christmas Films, the group's `EC` / `Live` programme types …) are not formats. */
  private def formatsOf(group: JsValue, session: JsValue): List[String] =
    (text(session \ "FormatDisplay").orElse(text(group \ "Format")).filter(ScreenFormats).toList ++
      (session \ "Collections").asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(c => text(c \ "Title")).flatMap(CollectionTags.get)).distinct

  private val ScreenFormats: Set[String] = Set("2D", "3D", "IMAX")

  private val CollectionTags: Map[String, String] = Map(
    "Audio Description" -> "Audio Described", "Subtitled" -> "Subtitled", "Captioned for hard of hearing" -> "Subtitled"
  )
}
