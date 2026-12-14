package services.cinemas.es

import java.time.{LocalDate, LocalDateTime, LocalTime}


import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.ScraperParse
import services.cinemas.es.SpanishFeedText.{certificate, fold}
import services.cinemas.es.TaquillaWire.given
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
object TaquillaParser {

  /** Every day the venue sells, off the calendar endpoint — a day with a
   *  zero count is not one. `None` when the body is JSON but no calendar (no
   *  `objects`), and a throw when it is not JSON at all, so the client fails the
   *  scrape instead of reading an error page as an empty venue. A venue selling
   *  nothing answers an empty `[]` or `{}`: an empty listing, not a failure. */
  def days(json: String): Option[Seq[LocalDate]] =
    Json.parse(json).as[TaquillaWire.Calendar].counts.map { counts =>
      counts.collect { case (day, n) if n > 0 => TimeValue.of(LocalDate.parse(day)) }.flatten.toSeq.sorted
    }

  /** One day's events → that day's rows, one per film. Throws on a body that is
   *  not a day's listing (no `objects` array) so the day's chunk is retried. */
  def day(json: String, cinema: Cinema): Seq[CinemaMovie] = {
    val wire   = Json.parse(json).as[TaquillaWire.Day]
    val events = wire.events.getOrElse(throw new IllegalStateException(s"taquilla.com day body has no events: ${json.take(200)}"))
    events.groupBy(_.mainEntityId).toSeq.flatMap {
      case (Some(id), shown @ (first +: _)) => film(id, first, shown, wire.entities.get(id.value.toString).flatMap(_.info), cinema)
      case _                                => Nil
    }.sortBy(_.movie.title)
  }

  private def film(id: TaquillaEntityId, first: TaquillaWire.Event, events: Seq[TaquillaWire.Event], info: Option[TaquillaWire.MovieInfo], cinema: Cinema): Option[CinemaMovie] = {
    val rawTitle  = first.entityName.orElse(first.eventName)
      .getOrElse(throw new IllegalStateException(s"taquilla.com film ${id.value} has no name"))
    val title     = cleanTitle(rawTitle)
    val showtimes = events.flatMap { e =>
      val date = e.datetime.flatMap(d => TimeValue.of(LocalDate.parse(d.take(10))))
      e.sessions.flatMap(s => date.flatMap(session(_, s, title)))
    }.distinctBy(s => (s.dateTime, s.bookingUrl)).sortBy(_.dateTime)

    def meta(pick: TaquillaWire.MovieInfo => Option[String]): Option[String] = info.flatMap(pick).filterNot(_ == "0")
    val releaseYear = meta(_.datePublished).flatMap(_.take(4).toIntOption)
    Option.when(showtimes.nonEmpty) {
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = meta(_.duration).flatMap(_.toIntOption).filter(_ > 0),
          releaseYear    = releaseYear,
          countries      = list(meta(_.countryOfOrigin)),
          genres         = list(meta(_.genres)),
          originalTitle  = meta(_.originalTitle).filterNot(_.equalsIgnoreCase(title)),
          rawTitle       = Option.when(title != rawTitle)(rawTitle),
          // `first_release` is the opening in Spain, a re-release's included: an upper bound, where no year is stated.
          releaseYearUpperBound = ScraperParse.premiereYear(meta(_.firstRelease)).filter(_ => releaseYear.isEmpty),
        ),
        cinema      = cinema,
        posterUrl   = first.entityImgUrl,
        filmUrl     = first.entityNameUrl.map(slug => s"${TaquillaClient.BaseUrl}/entradas/$slug"),
        synopsis    = meta(_.synopsis),
        cast        = list(meta(_.actors)),
        director    = list(meta(_.director)),
        showtimes   = showtimes,
        externalIds = Map("taquilla" -> id.value.toString) ++ meta(_.imdbId).filter(ImdbTitle.matches).map(CatalogueSources.Imdb -> _),
        trailerUrl  = meta(_.trailer),
        ageRating   = meta(_.contentRating).flatMap(certificate),
      )
    }
  }

  /** One session → a showtime: the event's day at the session's wall-clock time,
   *  booked at the chain's own ticketing page the session links (Taquilla's
   *  redirect when it names none). Its markers are its name's, plus the version
   *  the ticketing link asks for — entradas.com's `language=VOSE` names a VOSE
   *  session its plain name ("Vengadores: Doomsday") does not. */
  private def session(date: LocalDate, s: TaquillaWire.Session, title: String): Option[Showtime] =
    s.time.flatMap(t => TimeValue.of(LocalTime.parse(t))).map { time =>
      val sellLink = s.sellLink.map(_.replace("&amp;", "&"))
      val linked   = sellLink.flatMap(LinkLanguage.findFirstMatchIn(_)).map(m => s" (${m.group(1)})").getOrElse("")
      Showtime(LocalDateTime.of(date, time), sellLink.orElse(s.sminpriceUrl), None,
        formatTokens(s.sname.getOrElse("") + linked, title))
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
