package services.cinemas.es

import java.time.{LocalDate, LocalDateTime, LocalTime}


import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.ScraperParse
import services.cinemas.es.SpanishFeedTextFrozen.{certificate, field, fold}
import services.identity.vocabulary.CatalogueSources
import tools.TimeValue

/**
 * Pure JSON → `CinemaMovie` transformation for taquilla.com's venue endpoints
 * (see [[TaquillaClient]]). No I/O, so every rule is unit-testable against a
 * recorded fixture.
 *
 * A day's body is `objects[]` — one EVENT per film and language version shown
 * that day, each with its `sessions[]` (time, the session's own name, and the
 * chain's ticketing link) — plus `entity_map`, the films' catalogue rows
 * (original title, director, cast, runtime, certificate, synopsis). An event
 * belongs to a film by `main_entity_id`; a film shown both dubbed and in VOSE is
 * two events, so a row is the film, its showtimes the union of its events',
 * each tagged with the markers its session name carries.
 */
object TaquillaParserFrozen {

  /** Every day the venue sells, off the calendar endpoint — a day with a
   *  zero count is not one. `None` when the body is JSON but no calendar (no
   *  `objects`), and a throw when it is not JSON at all, so the client fails the
   *  scrape instead of reading an error page as an empty venue. A venue selling
   *  nothing answers an empty `[]` or `{}`: an empty listing, not a failure. */
  def days(json: String): Option[Seq[LocalDate]] = {
    val root = Json.parse(json)
    (root \ "objects").toOption.collect {
      case JsObject(days) =>
        days.collect { case (day, JsNumber(n)) if n > 0 => TimeValue.of(LocalDate.parse(day)) }.flatten.toSeq.sorted
      case JsArray(empty) if empty.isEmpty => Nil
    }
  }

  /** One day's events → that day's rows, one per film. Throws on a body that is
   *  not a day's listing (no `objects` array) so the day's chunk is retried. */
  def day(json: String, cinema: Cinema): Seq[CinemaMovie] = {
    val root    = Json.parse(json)
    val events  = (root \ "objects").asOpt[Seq[JsValue]]
      .getOrElse(throw new IllegalStateException(s"taquilla.com day body has no events: ${json.take(200)}"))
    val catalog = (root \ "entity_map").asOpt[JsObject].getOrElse(Json.obj())
    events.groupBy(e => (e \ "main_entity_id").asOpt[Long]).toSeq.flatMap {
      case (Some(id), shown @ (first +: _)) => film(id, first, shown, (catalog \ id.toString \ "details" \ "movie_info").toOption, cinema)
      case _                                => Nil
    }.sortBy(_.movie.title)
  }

  private def film(id: Long, first: JsValue, events: Seq[JsValue], info: Option[JsValue], cinema: Cinema): Option[CinemaMovie] = {
    val rawTitle  = field(first, "entity_name").orElse(field(first, "event_name"))
      .getOrElse(throw new IllegalStateException(s"taquilla.com film $id has no name"))
    val title     = cleanTitle(rawTitle)
    val showtimes = events.flatMap { e =>
      val date = field(e, "datetime").flatMap(d => TimeValue.of(LocalDate.parse(d.take(10))))
      (e \ "sessions").asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(s => date.flatMap(session(_, s, title)))
    }.distinctBy(s => (s.dateTime, s.bookingUrl)).sortBy(_.dateTime)

    def meta(key: String): Option[String] = info.flatMap(field(_, key)).filterNot(_ == "0")
    val releaseYear = meta("date_published").flatMap(_.take(4).toIntOption)
    Option.when(showtimes.nonEmpty) {
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = meta("duration").flatMap(_.toIntOption).filter(_ > 0),
          releaseYear    = releaseYear,
          countries      = list(meta("country_of_origin")),
          genres         = list(meta("genres")),
          originalTitle  = meta("original_title").filterNot(_.equalsIgnoreCase(title)),
          rawTitle       = Option.when(title != rawTitle)(rawTitle),
          // `first_release` is the opening in Spain, a re-release's included: an upper bound, where no year is stated.
          releaseYearUpperBound = ScraperParse.premiereYear(meta("first_release")).filter(_ => releaseYear.isEmpty),
        ),
        cinema      = cinema,
        posterUrl   = field(first, "entity_img_url"),
        filmUrl     = field(first, "entity_name_url").map(slug => s"${TaquillaClient.BaseUrl}/entradas/$slug"),
        synopsis    = meta("synopsis"),
        cast        = list(meta("actors")),
        director    = list(meta("director")),
        showtimes   = showtimes,
        externalIds = Map("taquilla" -> id.toString) ++ meta("imdb_id").filter(ImdbTitle.matches).map(CatalogueSources.Imdb -> _),
        trailerUrl  = meta("trailer"),
        ageRating   = meta("content_rating").flatMap(certificate),
      )
    }
  }

  /** One session → a showtime: the event's day at the session's wall-clock time,
   *  booked at the chain's own ticketing page the session links (Taquilla's
   *  redirect when it names none). Its markers are its name's, plus the version
   *  the ticketing link asks for — entradas.com's `language=VOSE` names a VOSE
   *  session its plain name ("Vengadores: Doomsday") does not. */
  private def session(date: LocalDate, s: JsValue, title: String): Option[Showtime] =
    field(s, "time").flatMap(t => TimeValue.of(LocalTime.parse(t))).map { time =>
      val sellLink = (s \ "p").asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(field(_, "sell_link")).headOption
        .map(_.replace("&amp;", "&"))
      val linked   = sellLink.flatMap(LinkLanguage.findFirstMatchIn(_)).map(m => s" (${m.group(1)})").getOrElse("")
      Showtime(LocalDateTime.of(date, time), sellLink.orElse(field(s, "sminprice_url")), None,
        formatTokens(field(s, "sname").getOrElse("") + linked, title))
    }
  /** The IMDb title id Taquilla's catalogue row states (50 of 53 recorded films): the catalogue take maps it to TMDB. */
  private val ImdbTitle = """tt\d+""".r
  private val LinkLanguage = """[?&]language=([A-Za-z.]+)""".r

  /** The markers the session's name adds to the film's — "VOSE Clayface",
   *  "Vengadores: Doomsday (Infinity Vision) - PREMIUM", "CAT Cronos" — as format
   *  tokens, the screen first and the version last, the spellings SensaCine's
   *  Spanish venues use. Only the markers the film's own title lacks count, so a
   *  film whose title has "3D" in it is not a 3D screening for that. An unknown
   *  marker (Yelmo's "XE") earns nothing. */
  def formatTokens(sessionName: String, filmTitle: String): List[String] = {
    val own   = fold(filmTitle)
    val extra = Markers.filter { case (pattern, _) =>
      pattern.findFirstIn(fold(sessionName)).isDefined && pattern.findFirstIn(own).isEmpty
    }.map(_._2)
    (ScreenOrder.filter(extra.contains) ++ VersionOrder.filter(extra.contains)).distinct
  }

  private val Markers: Seq[(scala.util.matching.Regex, String)] = Seq(
    """\b3d\b""".r                                   -> "3D",
    """\bimax\b""".r                                 -> "IMAX",
    """\b4dx\b""".r                                  -> "4DX",
    """\bscreen\s?x\b""".r                           -> "SCREENX",
    """\binfinity\s+vision\b""".r                    -> "INFINITY",
    """\bpremium\b""".r                              -> "PREMIUM",
    """\batmos\b""".r                                -> "ATMOS",
    // Yelmo prefixes the version ("VOSE Clayface"); Kinépolis spells it out
    // ("INGLÉS SUBTITULADO EN ESPAÑOL (VOSE)", "SUBTÍTULOS ESPAÑOL").
    """\b(?:vose|v\.o\.s\.e\.?|subtitulad[oa]|subtitulos)(?=\W|$)""".r -> "VOSE",
    """\(vo\)|\bv\.o\.(?=\W|$)""".r                  -> "VO",
    """\b(?:catalan|catala|vdcat|v\.d\.cat\.?|cat\.?)(?=\W|$)""".r -> "CAT",
    """\beuskera\b""".r                              -> "EUS",
  )
  private val ScreenOrder  = List("3D", "IMAX", "4DX", "SCREENX", "INFINITY", "PREMIUM", "ATMOS")
  private val VersionOrder = List("VO", "VOSE", "CAT", "EUS")

  /** The film's name without the "(Cine)" Taquilla files an event-cinema relay
   *  under ("Ballet El Cascanueces (Cine)", "Origen (Cine)") — its own catalogue
   *  category, not part of any title. */
  def cleanTitle(raw: String): String = {
    val stripped = CinemaTag.replaceFirstIn(raw, "").trim
    if (stripped.isEmpty) raw.trim else stripped
  }
  private val CinemaTag = """(?i)\s*\(cine\)\s*$""".r

  private def list(raw: Option[String]): Seq[String] =
    raw.toSeq.flatMap(ScraperParse.commaItems)
}
