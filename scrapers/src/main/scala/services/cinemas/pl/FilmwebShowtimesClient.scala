package services.cinemas.pl

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.time.{LocalDate, LocalTime}
import java.util.concurrent.TimeoutException

import scala.concurrent.duration.*
import scala.util.{Failure, Try}

import models.*
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{CinemaScraper, ListingFeed, ListingLedger, ListingPages, ScrapeClock, SourceUrlResolving}
import tools.{HttpFetch, HttpRead, JsonText, ParallelDetailFetch, TimeValue}

/**
 * Universal Filmweb showtimes scraper, driven by Filmweb's JSON API rather
 * than HTML scraping. Revives the approach of an old `FilmwebClient.fetch()`
 * (long since removed): Filmweb still serves a whole cinema's programme as
 * structured JSON, and the payload is now richer — every screening carries a
 * per-hour `orderLinks` map (multiplex booking deep-link, the
 * `?SC_CMP=FILMWEB` referral) plus a language-version flag
 * (`dubbing`/`subtitles`/`lektor`) we surface as format tokens.
 *
 * Two endpoints, same `api/v1` family the ratings [[services.enrichment.FilmwebClient]]
 * uses:
 *
 *   1. GET /api/v1/cinema/{cinemaId}/seances (no `date`)
 *      → JSON array of the cinema's WHOLE published programme, one element
 *        per (film, date, hours) screening. `film` is Filmweb's internal film
 *        id; `date` its day; `hours` a space-separated list of `HH.MM`;
 *        `orderLinks` maps each `HH.MM` to a booking URL; optional
 *        `dubbing`/`subtitles`/`lektor` give the language version. (The same
 *        call with `?date=` answers one day; walking seven of those was a
 *        horizon cap — measured 2026-10-30, the undated list equals the
 *        per-day ones summed, through every day a venue publishes.)
 *   2. GET /api/v1/title/{filmId}/info
 *      → { title, posterPath, year, ... }. Poster URL is
 *        `https://fwcdn.pl/fpo` + `posterPath.replace("$","3")`.
 *
 * `cinemaId` is Filmweb's INTERNAL cinema id (Poznań: Multikino=633, Kino
 * Muza=75, Rialto=78), distinct from the `/showtimes/<City>/<Name>-<id>` URL
 * id. One client instance serves one venue — adding a Filmweb-backed cinema is
 * a new instance with its (cinemaId, cinema) pair, no code change here (OCP).
 *
 * The programme page failing — an error, an unparseable body, a hang past
 * `pageTimeout` — fails the scrape, so a Filmweb that is down never reads as a
 * quiet venue. TMDB enriches synopsis/cast/director/runtime/genres
 * downstream, so this client leaves those empty and only carries the title,
 * poster, booking links and format tokens Filmweb actually provides.
 */
class FilmwebShowtimesClient(
  http:     HttpFetch,
  cinemaId: FilmwebCinemaId,
  override val cinema: Cinema,
  // How long the seances page may take before it counts as failed.
  pageTimeout: FiniteDuration = 1.minute
) extends CinemaScraper with SourceUrlResolving {

  import FilmwebShowtimesClient._

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(ApiBase)

  override def listingFeed: ListingFeed = ListingFeed.Filmweb

  override def sourceUrlResolving: Option[SourceUrlResolving] = Some(this)

  // The browser-renderable public page is the canonical
  // `/showtimes/<City>/<Name>-<id>`, resolved at boot from `/info` by
  // `resolveSourceUrl` (city + name aren't in our model). This pure value is the
  // no-network FALLBACK used only when that resolution fails: `/cinema/-<id>`
  // 301-redirects *toward* the canonical. (The bare `/showtimes/-<id>` form
  // returns the SPA shell with HTTP 200 but its router never resolves the
  // cinema, and `/cinema/-<id>` itself first hops to a `/showtimes/_/-<id>`
  // shell that a browser may not follow through — hence the canonical is
  // preferred and this is a fallback.)
  override def sourceUrl: Option[String] = Some(s"https://www.filmweb.pl/cinema/-$cinemaId")

  /** Resolve this venue's canonical /uptime link
   *  (`/showtimes/<City>/<Name>-<id>`) from Filmweb's `/cinema/<id>/info`, which
   *  carries the exact city + name Filmweb slugs into that URL. Tolerant: any
   *  failure (network, missing fields) yields `None` and the caller keeps the
   *  `/cinema/-<id>` [[sourceUrl]] fallback. */
  def resolveSourceUrl(): Option[String] =
    ListingPages.readOptional("filmweb-cinema-info")(HttpRead.page(http, cinemaInfoUrl(cinemaId))).flatMap(parseCinemaInfo)
      .map(info => canonicalSourceUrl(info.name, info.city, cinemaId))

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val seances = readSeances()
    if (seances.isEmpty) Seq.empty
    else {
      val infos = readInfos(seances)
      SlotsToMovies.foldBlocks(seances, _.filmId, _.showtimes, order = SlotsToMovies.MovieOrder.asGrouped) { (filmId, group, showtimes) =>
        movieOf(filmId, infos.get(filmId).flatten, group, showtimes)
      }
    }
  }

  // The whole programme in one page. A page that fails, doesn't parse or hangs
  // past `pageTimeout` (absent from the map) fails the scrape: a Filmweb that is
  // down must not read as a quiet venue.
  private def readSeances(): Seq[RawSeance] = {
    val url = seancesUrl(cinemaId)
    ParallelDetailFetch("filmweb-seances", Seq(url), pageTimeout, maxConcurrent = 1) { url =>
      Try(HttpRead.page(http, url)).map(parseSeances)
    }.getOrElse(url, Failure(new TimeoutException(s"Filmweb seances took longer than $pageTimeout"))).fold(throw _, identity)
  }

  // One /title/{id}/info per unique film, in parallel. A film whose info failed is still listed
  // under its seance's own title; only one with no such title is dropped, and only its page leaves
  // the listing incomplete.
  private def readInfos(seances: Seq[RawSeance])(using ListingLedger): Map[FilmwebId, Option[FilmInfo]] = {
    val infoReads = ListingPages.readEnrichment("filmweb-title-info", seances.map(_.filmId).distinct, id => titleInfoUrl(id),
      timeout = 1.minute) { url => parseFilmInfo(HttpRead.page(http, url)) }
    val titled = seances.filter(_.fallbackTitle.nonEmpty).map(_.filmId).toSet
    ListingPages.reportFailed(infoReads.filterNot(read => titled(read._1)).map(_._2))
    infoReads.flatMap { case (id, attempt) => attempt.toOption.map(id -> _) }.toMap
  }

  private def movieOf(filmId: FilmwebId, info: Option[FilmInfo], group: Seq[RawSeance], showtimes: Seq[Showtime]): Option[CinemaMovie] =
    info.flatMap(_.title).map(_.trim).filter(_.nonEmpty).orElse(group.flatMap(_.fallbackTitle).headOption).map { t =>
      CinemaMovie(
        movie       = Movie(
          title         = t,
          releaseYear   = info.flatMap(_.year),
          // Filmweb's `originalTitle` is the international/source title, a
          // strong TMDB-resolution hint for non-Polish films. Carry it only
          // when it actually differs from the displayed title — for Polish
          // films Filmweb echoes the Polish title there, which is redundant.
          originalTitle = info.flatMap(_.originalTitle).filter(_ != t)
        ),
        cinema      = cinema,
        posterUrl   = info.flatMap(_.posterUrl),
        filmUrl     = Some(filmPageUrl(filmId)),
        showtimes   = showtimes,
        externalIds = Map("filmweb" -> filmId.toString)
      )
    }

  /** Parse one seances response: each element's `date` and every one of its
   *  `hours` tokens form a screening `LocalDateTime`; an element missing either
   *  is dropped. A body that is not JSON throws — a failed read, not an empty
   *  programme. Pure + public so the spec can feed fixture bytes. */
  def parseSeances(json: String): Seq[RawSeance] =
    Json.parse(json).asOpt[JsArray].map(_.value.toSeq).getOrElse(Seq.empty).flatMap { js =>
      for {
        filmId <- (js \ "film").asOpt[Int].map(FilmwebId(_))
        date   <- (js \ "date").asOpt[String].flatMap(d => TimeValue.of(LocalDate.parse(d)))
      } yield {
        val format        = formatTokens(js)
        val orderLinks    = (js \ "orderLinks").asOpt[Map[String, String]].getOrElse(Map.empty)
        val fallbackTitle = jsonText(js \ "title")
        val showtimes = (js \ "hours").asOpt[String].getOrElse("")
          .split("\\s+").iterator.map(_.trim).filter(_.nonEmpty).flatMap { tok =>
            hourToTime(tok).map(time => Showtime(date.atTime(time), orderLinks.get(tok), None, format))
          }.toSeq
        RawSeance(filmId, showtimes, fallbackTitle)
      }
    }

  /** Parse one /title/{id}/info response into title + originalTitle + year +
   *  poster URL. Pure + public so the spec can feed fixture bytes. */
  def parseFilmInfo(json: String): Option[FilmInfo] =
    // An empty body (Filmweb answers an id it has no info for with an empty 204) is no info;
    // anything else that is not JSON throws: the page read failed, it is not "no info".
    Option.when(json.trim.nonEmpty)(Json.parse(json)).map { j =>
      FilmInfo(
        title         = (j \ "title").asOpt[String],
        originalTitle = jsonText(j \ "originalTitle"),
        year          = (j \ "year").asOpt[Int],
        posterUrl     = (j \ "posterPath").asOpt[String].filter(_.nonEmpty).map(posterUrlFor)
      )
    }
}

object FilmwebShowtimesClient {
  private val ApiBase     = "https://www.filmweb.pl/api/v1"
  private val PosterBase  = "https://fwcdn.pl/fpo"

  def cinemaInfoUrl(cinemaId: FilmwebCinemaId): String = s"$ApiBase/cinema/$cinemaId/info"

  /** What `/cinema/<id>/info` says of a venue: `{"name":"Kino nad Wartą",
   *  "city":"Koło","street":"Słowackiego 5",…,"lat":52.19659,"lon":18.64015}`.
   *  An id Filmweb does not know answers 204 with no body — `None`, as is a
   *  body without a name or city. */
  final case class CinemaInfo(name: String, city: String, street: Option[String], location: Option[GeoPoint])
  def parseCinemaInfo(body: String): Option[CinemaInfo] =
    JsonText.parsed(body).flatMap { js =>
      def field(key: String) = jsonText(js \ key)
      val location = for { lat <- (js \ "lat").asOpt[Double]; lon <- (js \ "lon").asOpt[Double] } yield GeoPoint(lat, lon)
      for { name <- field("name"); city <- field("city") } yield CinemaInfo(name, city, field("street"), location)
    }

  /** Filmweb's canonical public showtimes URL for a venue. The id is the stable
   *  key; the city + name segments are slugged the way Filmweb itself does —
   *  percent-encoded UTF-8 with spaces as `+`, which `URLEncoder.encode`
   *  reproduces exactly (verified against the live redirect target across many
   *  venues, incl. Polish-character cities and multi-word names). */
  def canonicalSourceUrl(name: String, city: String, cinemaId: FilmwebCinemaId): String = {
    def enc(s: String): String = URLEncoder.encode(s, StandardCharsets.UTF_8)
    s"https://www.filmweb.pl/showtimes/${enc(city)}/${enc(name)}-$cinemaId"
  }

  private val HourPat     = raw"""^${ScrapeClock.ClockPartsDotted}$$""".r

  /** Language-version flags Filmweb sets on a seance, mapped to the project's
   *  format-token vocabulary (mirrors `NoveKinoClient.FormatWord`). Only the
   *  flag(s) actually present on a given screening are emitted. */
  private val VersionTokens: Seq[(String, String)] = Seq(
    "subtitles" -> "NAP",
    "dubbing"   -> "DUB",
    "lektor"    -> "LEK"
  )

  def seancesUrl(cinemaId: FilmwebCinemaId): String = s"$ApiBase/cinema/$cinemaId/seances"

  def titleInfoUrl(filmId: FilmwebId): String = s"$ApiBase/title/$filmId/info"

  def filmPageUrl(filmId: FilmwebId): String = s"https://www.filmweb.pl/film/$filmId"

  /** Poster URL: prepend the film-poster bucket and swap the `$` size placeholder for `3`
   *  (500×720; `2` is a 140×200 thumbnail). The `ppo` bucket this was once built on answers 403
   *  AccessDenied for every poster (checked 2026-09-24), which took out every Filmweb-scraped
   *  poster on the web and every share card that had only those. */
  def posterUrlFor(posterPath: String): String =
    PosterBase + posterPath.replace("$", "3")

  /** The screen format first ("3D" where Filmweb flags the seance; it states no "2D"), then the language version. */
  private def formatTokens(js: JsValue): List[String] =
    Option.when((js \ "3D").asOpt[Boolean].contains(true))("3D").toList ++ VersionTokens.collect { case (field, token) if (js \ field).asOpt[String].exists(_.nonEmpty) => token }.toList

  private def hourToTime(token: String): Option[LocalTime] =
    HourPat.findFirstMatchIn(token).flatMap(ScrapeClock.clockAt(_, 1))

  /** One screening row from the seances endpoint: the film id, the parsed
   *  showtimes (date + hour + booking link + format), and Filmweb's optional
   *  inline `title` (a fallback when /title/info doesn't resolve a title). */
  case class RawSeance(filmId: FilmwebId, showtimes: Seq[Showtime], fallbackTitle: Option[String])

  /** Distilled /title/{id}/info — the fields this client needs. */
  case class FilmInfo(
    title:         Option[String],
    originalTitle: Option[String],
    year:          Option[Int],
    posterUrl:     Option[String]
  )
}
