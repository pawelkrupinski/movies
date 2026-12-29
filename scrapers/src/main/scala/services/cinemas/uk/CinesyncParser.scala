package services.cinemas.uk

import java.time.{Duration, LocalDate, LocalDateTime, OffsetDateTime}
import models.*
import services.cinemas.uk.SchemaOrgWire.{MovieNode, Named, ScreeningNode}
import services.cinemas.common.{AgeRating, ScrapeHorizon}
import tools.{JsonLdNodes, TimeValue}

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

  private val FilmPage = """<loc>\s*https?://[^/<\s]+(/movies/[^<\s]+)\s*</loc>""".r
  private val Room     = """ – ([^–]+)$""".r

  /** The paths of the venue's film pages (`/movies/<slug>`), from its sitemap. */
  def moviePaths(sitemap: String): Seq[String] = {
    require(sitemap.contains("<urlset"), "the Cinesync sitemap is no <urlset> — the site changed")
    FilmPage.findAllMatchIn(sitemap).map(_.group(1).nn).toSeq.distinct // `.nn`: the group is mandatory
  }

  /** The film a page describes with its screenings within the horizon of `today`; `None` when none is on sale. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val nodes = JsonLdNodes.of(html)
    val movie = nodes.ofType("Movie").headOption.map(_.as[MovieNode]).getOrElse(throw new IllegalStateException(s"no Movie in the JSON-LD of $url — the Cinesync template changed"))
    val showtimes = nodes.ofType("ScreeningEvent").map(_.as[ScreeningNode]).flatMap(screening).filter(st => ScrapeHorizon.includes(today)(st.dateTime.toLocalDate)).sortBy(_.dateTime)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie = Movie(
        title          = text(movie.name).getOrElse(throw new IllegalStateException(s"no title on $url")),
        runtimeMinutes = text(movie.duration).flatMap(runtime),
        releaseYear    = text(movie.datePublished).flatMap(date => TimeValue.of(LocalDate.parse(date.take(10)).getYear)),
        countries      = names(movie.countryOfOrigin),
        genres         = movie.genre),
      cinema     = cinema,
      posterUrl  = movie.imageUrls.flatMap(_.headOption).orElse(text(movie.imageUrl)),
      filmUrl    = Some(url),
      synopsis   = text(movie.description),
      cast       = names(movie.actor),
      director   = names(movie.director),
      showtimes  = showtimes,
      trailerUrl = movie.trailerUrl,
      ageRating  = text(movie.contentRating).flatMap(AgeRating.normalize)))
  }

  private def screening(event: ScreeningNode): Option[Showtime] = for
    start <- text(event.startDate).flatMap(localStart)
  yield Showtime(
    dateTime   = start,
    bookingUrl = event.bookingUrl,
    room       = text(event.name).flatMap(Room.findFirstMatchIn(_)).map(_.group(1).nn.trim).filter(_.nonEmpty)) // `.nn`: the group is mandatory

  /** The venue's wall clock at an instant: the platform writes `…Z` in winter and `…+01:00` in summer. */
  private def localStart(instant: String): Option[LocalDateTime] =
    TimeValue.of(OffsetDateTime.parse(instant).atZoneSameInstant(TimeZones.UnitedKingdom).toLocalDateTime)

  private def runtime(iso: String): Option[Int] = TimeValue.of(Duration.parse(iso).toMinutes.toInt).filter(_ > 0)

  private def text(field: Option[String]): Option[String] = field.map(_.trim).filter(_.nonEmpty)

  private def names(credits: Seq[Named]): Seq[String] = credits.flatMap(credit => text(credit.name))
}
