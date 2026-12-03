package services.cinemas.uk

import java.time.{Duration, LocalDate, LocalDateTime, OffsetDateTime}

import scala.util.Try

import models.*
import play.api.libs.json.{JsObject, JsValue}
import services.cinemas.common.{AgeRating, ScrapeHorizon}
import tools.JsonLdNodes

/**
 * Pure parser for a Cinesync venue's own site (`<venue>.co.uk`: the CINEsync booking platform's Next.js website, one
 * venue per site, captured 2026-12-03):
 *
 *  - `/sitemap.xml` names every film page of the venue (`/movies/<slug>`), a film with nothing on sale yet and an
 *    event (a baby class) included;
 *  - a film page's JSON-LD holds the `Movie` (title, running time, genres, certificate, synopsis, poster, people,
 *    trailer) and one `ScreeningEvent` for EVERY screening of the film on sale — to 2027-09 at Lumiere Romford, so the
 *    page is not a window: its `startDate` is an instant (`Z` in winter, `+01:00` in summer), its name ends in the
 *    room ("Die Hard – Screen 7") and its offer links the day's booking page.
 *
 * The platform's own API (`<venue>.api.cinesync.io`) answers 403 to a plain fetch; the sites render the same data.
 */
object CinesyncParser {

  private val Location = """<loc>\s*([^<\s]+)\s*</loc>""".r
  private val Room     = """ – ([^–]+)$""".r

  /** The paths of the venue's film pages (`/movies/<slug>`), from its sitemap. */
  def moviePaths(sitemap: String): Seq[String] = {
    require(sitemap.contains("<urlset"), "the Cinesync sitemap is no <urlset> — the site changed")
    Location.findAllMatchIn(sitemap).map(m => Try(java.net.URI.create(m.group(1)).getPath).getOrElse("")).filter(_.startsWith("/movies/")).toSeq.distinct
  }

  /** The film a page describes with its screenings within the horizon of `today`; `None` when none is on sale. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val nodes = JsonLdNodes.of(html)
    val movie = nodes.ofType("Movie").headOption.getOrElse(throw new IllegalStateException(s"no Movie in the JSON-LD of $url — the Cinesync template changed"))
    val showtimes = nodes.ofType("ScreeningEvent").flatMap(screening).filter(st => ScrapeHorizon.includes(today)(st.dateTime.toLocalDate)).sortBy(_.dateTime)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie = Movie(
        title          = text(movie, "name").getOrElse(throw new IllegalStateException(s"no title on $url")),
        runtimeMinutes = text(movie, "duration").flatMap(runtime),
        releaseYear    = text(movie, "datePublished").flatMap(date => Try(LocalDate.parse(date.take(10)).getYear).toOption),
        countries      = names(movie, "countryOfOrigin"),
        genres         = (movie \ "genre").asOpt[Seq[String]].getOrElse(Nil)),
      cinema     = cinema,
      posterUrl  = (movie \ "image").asOpt[Seq[String]].flatMap(_.headOption).orElse(text(movie, "image")),
      filmUrl    = Some(url),
      synopsis   = text(movie, "description"),
      cast       = names(movie, "actor"),
      director   = names(movie, "director"),
      showtimes  = showtimes,
      trailerUrl = (movie \ "trailer" \ "contentUrl").asOpt[String],
      ageRating  = text(movie, "contentRating").flatMap(AgeRating.normalize)))
  }

  private def screening(event: JsObject): Option[Showtime] = for {
    start <- text(event, "startDate").flatMap(localStart)
  } yield Showtime(
    dateTime   = start,
    bookingUrl = (event \ "offers" \ "url").asOpt[String],
    room       = text(event, "name").flatMap(Room.findFirstMatchIn(_)).map(_.group(1).trim).filter(_.nonEmpty))

  /** The venue's wall clock at an instant: the platform writes `…Z` in winter and `…+01:00` in summer. */
  private def localStart(instant: String): Option[LocalDateTime] =
    Try(OffsetDateTime.parse(instant).atZoneSameInstant(TimeZones.UnitedKingdom).toLocalDateTime).toOption

  private def runtime(iso: String): Option[Int] = Try(Duration.parse(iso).toMinutes.toInt).toOption.filter(_ > 0)

  private def text(node: JsValue, field: String): Option[String] = (node \ field).asOpt[String].map(_.trim).filter(_.nonEmpty)

  private def names(node: JsValue, field: String): Seq[String] = (node \ field).asOpt[Seq[JsValue]].getOrElse(Nil).flatMap(text(_, "name"))
}
