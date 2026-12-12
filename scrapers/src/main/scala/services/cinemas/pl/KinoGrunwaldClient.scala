package services.cinemas.pl

import java.time.{DayOfWeek, LocalDate, LocalDateTime, LocalTime}
import java.time.temporal.TemporalAdjusters


import models.*
import play.api.libs.json.*
import services.cinemas.common.{ListingLedger, ScraperParse, ScrapedSlot, SingleSiteScraper, SlotsToMovies}
import tools.{HttpFetch, HttpRead, ReadOutcome, TimeValue}

/**
 * Kino Grunwald (Olsztynek). Since 2026-11-28 its site (`kino.olsztynek.com.pl`) is a small
 * JS app whose whole programme is one JSON file, `data/repertuar.json`: `movies` (`id`,
 * `title`, `poster`, …) and `screenings` (`movieId`, `date` `yyyy-MM-dd`, `time` `HH:mm`).
 * The feed also carries weeks the cinema has planned but not published: a screening marked
 * `draft: true`, or one whose cinema week is listed in `draftWeeks`. The site's own
 * `getPublishedScreenings` hides both, and so does this client.
 */
class KinoGrunwaldClient(http: HttpFetch, override val cinema: Cinema = KinoGrunwald,
                      today: => LocalDate
) extends SingleSiteScraper {

  protected def siteUrl: String = KinoGrunwaldClient.PageUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    HttpRead.jsonObject(http, KinoGrunwaldClient.FeedUrl)(feed => ReadOutcome.Answered(KinoGrunwaldClient.parse(feed, cinema, today))).required
}

object KinoGrunwaldClient {

  val PageUrl: String = "https://kino.olsztynek.com.pl"
  val FeedUrl: String = s"$PageUrl/data/repertuar.json"

  /** What a `movies[]` entry offers beyond the title and poster: `genre` ("Animacja / Familijny"), `duration`
    * (minutes), `ageRating` ("7+", "b.o." for none), `description`, `trailerUrl` (blank on most) and `version`
    * ("Dubbing PL", "Napisy PL", "PL"). The premiere date is the Polish opening, not a production year, and
    * is left out: the model has no field for it on a listing. */
  private final case class Film(
    title: String, poster: Option[String], genres: Seq[String], runtime: Option[Int], ageRating: Option[String],
    synopsis: Option[String], trailer: Option[String], format: List[String]
  )

  private def filmOf(movie: JsObject, title: String): Film = {
    def text(key: String) = ScraperParse.jsonText(movie \ key)
    Film(
      title, text("poster"),
      text("genre").toSeq.flatMap(_.split("/")).map(_.trim).filter(_.nonEmpty),
      (movie \ "duration").asOpt[Int].filter(_ > 0),
      text("ageRating").filterNot(_.equalsIgnoreCase("b.o.")),
      text("description"), text("trailerUrl"), text("version").toList.flatMap(versionFormat)
    )
  }

  /** "Dubbing PL" -> DUB, "Napisy PL" -> NAP; "PL" / "Polski" name no version, and a film billed in both ("Dubbing /
    * Napisy PL") says nothing about one screening. */
  private[pl] def versionFormat(version: String): List[String] = {
    val lower = version.toLowerCase(java.util.Locale.ROOT)
    (lower.contains("dubbing"), lower.contains("napisy")) match {
      case (true, false) => List("DUB")
      case (false, true) => List("NAP")
      case _             => Nil
    }
  }

  def parse(feed: JsObject, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val films = (feed \ "movies").asOpt[Seq[JsObject]].getOrElse(Nil).flatMap { movie =>
      for (id <- (movie \ "id").asOpt[String]; title <- (movie \ "title").asOpt[String].map(_.trim).filter(_.nonEmpty))
        yield id -> filmOf(movie, title)
    }.toMap
    val draftWeeks = (feed \ "draftWeeks").asOpt[Seq[String]].getOrElse(Nil).flatMap(day => TimeValue.of(LocalDate.parse(day))).toSet
    val slots = (feed \ "screenings").asOpt[Seq[JsObject]].getOrElse(Nil)
      .filterNot(screening => (screening \ "draft").asOpt[Boolean].contains(true))
      .flatMap(screening => slotOf(screening, films))
      .filter(slot => !slot.dateTime.toLocalDate.isBefore(today) && !draftWeeks.contains(cinemaWeekFriday(slot.dateTime.toLocalDate)))
    val described = films.values.map(film => film.title -> film).toMap
    SlotsToMovies.basic(slots, cinema).map { listed =>
      described.get(listed.movie.title).fold(listed) { film =>
        listed.copy(
          movie      = listed.movie.copy(runtimeMinutes = film.runtime, genres = film.genres),
          synopsis   = film.synopsis, trailerUrl = film.trailer, ageRating = film.ageRating
        )
      }
    }
  }

  private def slotOf(screening: JsObject, films: Map[String, Film]): Option[ScrapedSlot] =
    for {
      film <- (screening \ "movieId").asOpt[String].flatMap(films.get)
      date <- (screening \ "date").asOpt[String].flatMap(day => TimeValue.of(LocalDate.parse(day)))
      time <- (screening \ "time").asOpt[String].flatMap(clock => TimeValue.of(LocalTime.parse(clock)))
    } yield ScrapedSlot(film.title, LocalDateTime.of(date, time), posterUrl = film.poster, format = film.format)

  /** The Friday that opens the cinema week holding `day`: the venue plays Friday to Tuesday and
    * files a Wednesday or Thursday under the coming Friday (the site's `getCinemaWeekFriday`). */
  private[pl] def cinemaWeekFriday(day: LocalDate): LocalDate =
    day.plusDays(2).`with`(TemporalAdjusters.previousOrSame(DayOfWeek.FRIDAY))
}
