package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}
import tools.TimeValue

/**
 * Pure reading of a Stellar3 box office's event search (Beau Sejour, Guernsey, captured 2026-12-07): `records`, a record a SCREENING of a
 * show (`idshow`, a `datetime` like "2026-12-10 19:00:00.000", the screen in `venue`; the venue's other screens and live shows share
 * the answer and are left out by screen and `show_type` 5, the cinema's), with
 *
 *  - `name`, `age_rating` ("PG") and `video_url` (a YouTube embed, a newline after it);
 *  - `web_information`, the venue's write-up as HTML: "About the film"'s paragraph, and an event table of "Certificate", "Running time"
 *    ("1 hour 25 minutes") and "Genre" ("Holiday family, comedy, musical") rows;
 *  - `bookurl`, the screening's booking page.
 *
 * `running_time` is the slot, longer than the film, so the write-up's table is the running time. It offers no cast, director, year,
 * country or poster. A show with several performances answers one record each.
 */
object Stellar3CinemaParserFrozen {

  private val CinemaShow = "5"

  def films(json: String, screen: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val records = (Json.parse(json) \ "records").validate[Seq[JsObject]].getOrElse(throw new IllegalArgumentException("no 'records' in the event search — the box office changed"))
    val screenings = records.filter(record => text(record, "venue").contains(screen) && text(record, "show_type").contains(CinemaShow))
      .filter(record => time(record).exists(at => ScrapeHorizon.includes(today)(at.toLocalDate)))
    screenings.groupBy(text(_, "name").getOrElse("")).toSeq.sortBy(_._2.flatMap(time(_)).min).flatMap { case (_, shows) =>
      shows.sortBy(time(_)) match {
        case sorted @ (first +: _) => film(first, sorted, cinema)
        case _                     => None
      }
    }
  }

  private def film(first: JsObject, shows: Seq[JsObject], cinema: Cinema): Option[CinemaMovie] = {
    val sheet = Jsoup.parse(text(first, "web_information").getOrElse(""))
    val facts = sheet.select("tr").asScala.flatMap(row => row.select("th, td").asScala.map(_.text.plain).toSeq match {
      case Seq(label, value, _*) => Some(label.toLowerCase(java.util.Locale.ROOT) -> value)
      case _                     => None
    }).toMap
    text(first, "name").map(_.plain).filter(_.nonEmpty).map(title => CinemaMovie(
      movie      = UkText.movieTitled(title).copy(runtimeMinutes = facts.get("running time").flatMap(_.hoursAndMinutes), genres = facts.get("genre").toSeq.flatMap(_.split(",").map(_.plain).filter(_.nonEmpty))),
      cinema     = cinema,
      synopsis   = sheet.select("h2").asScala.find(_.text.plain.equalsIgnoreCase("About the film")).flatMap(h => Option(h.nextElementSibling)).map(_.text.plain).filter(_.nonEmpty),
      showtimes  = shows.flatMap(show => time(show).map(Showtime(_, text(show, "bookurl"), None, Nil))),
      trailerUrl = text(first, "video_url").map(_.trim).flatMap(ScraperParse.canonicalTrailer(_)),
      ageRating  = AgeRating.normalize(text(first, "age_rating").orElse(facts.get("certificate")))))
  }

  private def time(record: JsObject): Option[LocalDateTime] =
    text(record, "datetime").flatMap(printed => TimeValue.of(LocalDateTime.parse(printed.replace(' ', 'T'))))

  private def text(record: JsObject, key: String): Option[String] = (record \ key).asOpt[String].filter(_.nonEmpty)
}
