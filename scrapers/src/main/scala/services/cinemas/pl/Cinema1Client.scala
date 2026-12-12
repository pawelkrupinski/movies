package services.cinemas.pl

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime, OffsetDateTime}

import scala.concurrent.duration.*

import models.*
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{SiteFilmId, SiteScreenId, SiteScreeningId, SlotsToMovies}
import services.cinemas.common.{AgeRating, CinemaScraper, ListingLedger, ListingPages, ScraperParse}
import tools.{HttpFetch, HttpRead, JsonText, TimeValue}

/**
 * Cinema1 (Gdańsk Morena) — a single-venue booking site built on the
 * "POSitive Cinema" Angular SPA platform (`bilety.cinemaone.pl`). The venue
 * used to run the legacy MSI portal (still modelled as an `MsiVenue` in
 * `CinemaScraperCatalog` until this client replaced it); a 2026 platform
 * migration replaced that server-rendered site with a client-rendered SPA
 * shell that returns no HTML to scrape (confirmed via the 2026-09
 * Filmweb-diff investigation — every scrape came back empty).
 *
 * The SPA fetches its own runtime config from `/assets/config.json`, which
 * exposes the real REST backend (`restapi.cinemaone.pl`) and the venue's own
 * `cinemaId` — so this client talks to that JSON API directly instead of
 * rendering the SPA. Three calls:
 *   - `GET /cinema/{cinemaId}/screening?dateTimeFrom=…&dateTimeTo=…` — every
 *     showtime in the window, grouped by `movieId`. The window runs a year
 *     out from `today`; the API only ever returns what the venue has actually
 *     published (in practice ~3-4 weeks), so this is not a horizon cap (see
 *     feedback_never_limit_scrape_horizon.md) — a real future showtime is
 *     never excluded by the query range.
 *   - `GET /movie/{movieId}` — one call per DISTINCT film in the window
 *     (fetched in parallel), for title/synopsis/cast/director/poster/rating.
 *   - `GET /cinema/{cinemaId}/screenhead` — once, for the screenId → room
 *     name map ("Sala 1"…"Sala 6").
 *
 * The public booking link for a showtime is the SPA's own deep link:
 * `https://bilety.cinemaone.pl/pl/screen?screeningId={id}&cinemaId={id}`.
 */
class Cinema1Client(
  http:     HttpFetch,
  override val cinema: Cinema,
  cinemaId: Cinema1Id,
  today:    => LocalDate
) extends CinemaScraper {

  import Cinema1Client._

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(ApiUrl, BookingBase)
  override def sourceUrl: Option[String] = Some(s"$BookingBase/pl/cinema?cinemaId=$cinemaId")

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    // Not wrapped in a Try: the listing is the whole scrape, so a failed fetch has
    // to surface as a failed (red) scrape with its cause, not an empty (white) one.
    // The per-film and room lookups below stay tolerant — they only enrich.
    val day        = today
    val screenings = parseScreenings(HttpRead.page(http, screeningsUrl(cinemaId, day.atStartOfDay, day.plusYears(1).atStartOfDay)))
    if (screenings.isEmpty) return Seq.empty

    val roomByScreen = ListingPages.readOptional("cinema1-rooms")(HttpRead.page(http, screenHeadUrl(cinemaId))).map(parseScreenHeads).getOrElse(Map.empty)

    val movieIds  = screenings.map(_.movieId).distinct
    val movieById = ListingPages.readMore("cinema1-movies", movieIds, movieUrl, timeout = 1.minute) { url =>
      Option(HttpRead.page(http, url)).flatMap(parseMovie)
    }.toMap

    SlotsToMovies.foldBlocks(screenings, _.movieId,
      s => Seq(Showtime(s.dateTime, Some(bookingUrl(cinemaId, s.screeningId)), roomByScreen.get(s.screenId), s.format)),
      distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.asGrouped) { (movieId, _, showtimes) =>
      movieById.getOrElse(movieId, None).map { m =>
        CinemaMovie(
          movie     = Movie(m.title, m.runtimeMinutes, m.releaseYear, countries = m.countries, genres = m.genres,
                          originalTitle = m.originalTitle, releaseYearUpperBound = m.premiereYear),
          cinema    = cinema,
          posterUrl = m.posters.headOption,
          synopsis  = m.synopsis,
          cast      = m.cast,
          director  = m.director,
          showtimes = showtimes,
          ageRating = m.ageRating
        )
      }
    }
  }
}

object Cinema1Client {

  val BookingBase = "https://bilety.cinemaone.pl"
  val ApiUrl      = "https://restapi.cinemaone.pl/api"

  private val Iso = DateTimeFormatter.ISO_LOCAL_DATE_TIME

  def screeningsUrl(cinemaId: Cinema1Id, from: LocalDateTime, to: LocalDateTime): String =
    s"$ApiUrl/cinema/$cinemaId/screening?dateTimeFrom=${Iso.format(from)}&dateTimeTo=${Iso.format(to)}"
  def screenHeadUrl(cinemaId: Cinema1Id): String = s"$ApiUrl/cinema/$cinemaId/screenhead"
  def movieUrl(movieId: SiteFilmId): String       = s"$ApiUrl/movie/$movieId"
  def bookingUrl(cinemaId: Cinema1Id, screeningId: SiteScreeningId): String =
    s"$BookingBase/pl/screen?screeningId=$screeningId&cinemaId=$cinemaId"

  private[cinemas] case class RawScreening(
    screeningId: SiteScreeningId, movieId: SiteFilmId, screenId: SiteScreenId, dateTime: LocalDateTime, format: List[String])

  private[cinemas] case class MovieInfo(
    title: String, synopsis: Option[String], cast: Seq[String], director: Seq[String],
    runtimeMinutes: Option[Int], releaseYear: Option[Int], countries: Seq[String],
    genres: Seq[String], posters: Seq[String], ageRating: Option[String],
    originalTitle: Option[String], premiereYear: Option[Int])

  /** One screening → a `RawScreening`, or `None` on a malformed entry (missing
   *  id/movieId/screenId, or an unparseable `screeningTimeFrom`) — dropped
   *  individually rather than failing the whole response. A body that isn't a
   *  JSON array at all THROWS — a failed read, not an empty listing (`[]`). */
  private[cinemas] def parseScreenings(raw: String): Seq[RawScreening] =
    Json.parse(raw).as[JsArray].value.toSeq.flatMap { s =>
      for {
        id       <- (s \ "id").asOpt[String]
        movieId  <- (s \ "movieId").asOpt[String]
        screenId <- (s \ "screenId").asOpt[String]
        dt       <- (s \ "screeningTimeFrom").asOpt[String].flatMap(t => TimeValue.of(OffsetDateTime.parse(t).toLocalDateTime))
      } yield RawScreening(SiteScreeningId(id), SiteFilmId(movieId), SiteScreenId(screenId), dt, formatOf(s))
    }

  // `printType` ("2D"/"3D"/…) is almost always the unremarkable "2D" default,
  // so only surface it when it's something else (matches CinemaCityClient's
  // convention of calling out the exception, not the common case).
  // `speakingType` DUB/NAPISY/ORG maps to the same DUB/NAP badge vocabulary
  // every other Polish scraper uses; "ORG" (original version) gets no badge.
  private def formatOf(s: JsValue): List[String] = List(
    (s \ "printType").asOpt[String].filter(_.nonEmpty).filterNot(_ == "2D"),
    (s \ "speakingType").asOpt[String] match {
      case Some("DUB")    => Some("DUB")
      case Some("NAPISY") => Some("NAP")
      case _              => None
    }
  ).flatten

  private[cinemas] def parseScreenHeads(raw: String): Map[SiteScreenId, String] =
    JsonText.parsed(raw).flatMap(_.asOpt[JsArray]).toSeq.flatMap(_.value).flatMap { s =>
      for {
        id   <- (s \ "id").asOpt[String]
        name <- (s \ "name").asOpt[String].filter(_.nonEmpty)
      } yield SiteScreenId(id) -> name
    }.toMap

  /** One `/movie/{id}` response → a `MovieInfo`, or `None` when it has no
   *  usable title (a malformed/blank response). */
  private[cinemas] def parseMovie(raw: String): Option[MovieInfo] =
    for {
      j <- JsonText.parsed(raw)
      t <- jsonText(j \ "title")
    } yield MovieInfo(
      title          = t,
      synopsis       = jsonText(j \ "description"),
      cast           = splitNames((j \ "filmCast").asOpt[String]),
      director       = splitNames((j \ "director").asOpt[String]),
      runtimeMinutes = (j \ "duration").asOpt[Int].filter(_ > 0),
      // `yearOfProduction` is populated only occasionally; the Polish premiere date is a distribution date,
      // never the film's year, so it bounds the year (`premiereYear`) instead.
      releaseYear    = (j \ "yearOfProduction").asOpt[String].filter(_.nonEmpty).flatMap(y => y.toIntOption),
      // A co-production ("UK, France, The United States of America") is one
      // comma-joined string with a stray leading space; split into one
      // Movie.countries entry per country, matching every other scraper.
      countries      = splitNames((j \ "country").asOpt[String]),
      genres         = (j \ "genres").asOpt[Seq[JsObject]].getOrElse(Seq.empty)
                         .flatMap(g => (g \ "name").asOpt[String]).filter(_.nonEmpty),
      posters        = (j \ "posters").asOpt[Seq[String]].getOrElse(Seq.empty).filter(_.nonEmpty),
      ageRating      = AgeRating.normalizeDroppingNoRestriction(
                         (j \ "ratings").asOpt[Seq[JsObject]].getOrElse(Seq.empty)
                           .flatMap(r => (r \ "value").asOpt[String]).headOption),
      originalTitle  = jsonText(j \ "originalTitle").filterNot(_.equalsIgnoreCase(t)),
      premiereYear   = ScraperParse.premiereYear(jsonText(j \ "premiereDate"))
    )

  private def splitNames(raw: Option[String]): Seq[String] =
    ScraperParse.commaItems(raw.getOrElse(""))
}
