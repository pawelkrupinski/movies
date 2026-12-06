package services.cinemas.pl

import java.time.{DayOfWeek, LocalDate, LocalDateTime, LocalTime}
import java.time.temporal.TemporalAdjusters

import scala.util.Try

import models.*
import play.api.libs.json.*
import services.cinemas.common.{ListingLedger, ScrapedSlot, SingleSiteScraper, SlotsToMovies}
import tools.{HttpFetch, HttpRead, ReadOutcome}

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

  private final case class Film(title: String, poster: Option[String])

  def parse(feed: JsObject, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val films = (feed \ "movies").asOpt[Seq[JsObject]].getOrElse(Nil).flatMap { movie =>
      for (id <- (movie \ "id").asOpt[String]; title <- (movie \ "title").asOpt[String].map(_.trim).filter(_.nonEmpty))
        yield id -> Film(title, (movie \ "poster").asOpt[String].filter(_.nonEmpty))
    }.toMap
    val draftWeeks = (feed \ "draftWeeks").asOpt[Seq[String]].getOrElse(Nil).flatMap(day => Try(LocalDate.parse(day)).toOption).toSet
    val slots = (feed \ "screenings").asOpt[Seq[JsObject]].getOrElse(Nil)
      .filterNot(screening => (screening \ "draft").asOpt[Boolean].contains(true))
      .flatMap(screening => slotOf(screening, films))
      .filter(slot => !slot.dateTime.toLocalDate.isBefore(today) && !draftWeeks.contains(cinemaWeekFriday(slot.dateTime.toLocalDate)))
    SlotsToMovies.basic(slots, cinema)
  }

  private def slotOf(screening: JsObject, films: Map[String, Film]): Option[ScrapedSlot] =
    for {
      film <- (screening \ "movieId").asOpt[String].flatMap(films.get)
      date <- (screening \ "date").asOpt[String].flatMap(day => Try(LocalDate.parse(day)).toOption)
      time <- (screening \ "time").asOpt[String].flatMap(clock => Try(LocalTime.parse(clock)).toOption)
    } yield ScrapedSlot(film.title, LocalDateTime.of(date, time), posterUrl = film.poster)

  /** The Friday that opens the cinema week holding `day`: the venue plays Friday to Tuesday and
    * files a Wednesday or Thursday under the coming Friday (the site's `getCinemaWeekFriday`). */
  private[pl] def cinemaWeekFriday(day: LocalDate): LocalDate =
    day.plusDays(2).`with`(TemporalAdjusters.previousOrSame(DayOfWeek.FRIDAY))
}
