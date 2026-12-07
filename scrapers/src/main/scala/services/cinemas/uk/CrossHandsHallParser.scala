package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, ScrapeHorizon}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of the Cross Hands Hall & Cinema's films shop (a Squarespace Commerce store, `/store/films?format=json`, captured
 * 2026-12-07): every film is a product with
 *
 *  - `title`, `assetUrl` (the poster) and `fullUrl` (its product page, the booking link);
 *  - `excerpt`: the venue's own sections, each an `h4` heading and the text after it: "Film Description", "Show Times", "Age Rating" and
 *    "Runtime" ("2 hours and 8 minutes");
 *  - `structuredContent.variants`: one a seat location, a day and time and an age band, the day and time said in words ("Friday the
 *    11th of December 2026 at 7pm"), so the days on sale are the distinct ones.
 *
 * It offers no cast, director, year, country, genre or trailer. The listing answers every product at once.
 */
object CrossHandsHallParser {

  private val OrdinalOf = """(?i)\bthe\s+(?=\d)|(?<=\d)(?:st|nd|rd|th)?\s+of\s+""".r

  def films(json: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val shop  = Json.parse(json)
    val items = (shop \ "items").validate[Seq[JsObject]].getOrElse(throw new IllegalArgumentException("no 'items' in the films shop — not a Squarespace store collection"))
    require(!(shop \ "pagination" \ "nextPage").asOpt[Boolean].contains(true), "the films shop has a next page: read it too")
    items.flatMap(filmOf(_, origin, cinema, today))
  }

  private def filmOf(item: JsObject, origin: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val sections = sectionsOf((item \ "excerpt").asOpt[String].getOrElse(""))
    val url      = (item \ "fullUrl").asOpt[String].map(origin + _)
    val showtimes = daysOf(item, today).map(Showtime(_, url, None, Nil))
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie     = UkText.movieTitled((item \ "title").as[String].plain).copy(runtimeMinutes = sections.get("Runtime").flatMap(_.hoursAndMinutes)),
      cinema    = cinema,
      posterUrl = (item \ "assetUrl").asOpt[String],
      filmUrl   = url,
      synopsis  = sections.get("Film Description"),
      showtimes = showtimes,
      ageRating = sections.get("Age Rating").flatMap(AgeRating.normalize)))
  }

  /** Every distinct day and time a variant is sold for, within the horizon, in order. */
  private def daysOf(item: JsObject, today: LocalDate): Seq[LocalDateTime] =
    (item \ "structuredContent" \ "variants").asOpt[Seq[JsValue]].getOrElse(Nil)
      .flatMap(variant => (variant \ "attributes" \ "Date and Time").asOpt[String])
      .distinct.flatMap(spoken(_, today))
      .filter(at => ScrapeHorizon.includes(today)(at.toLocalDate)).sorted

  /** "Friday the 11th of December 2026 at 7pm" read as the printed day and time ([[UkPrintedDay.spokenSlot]]). */
  private def spoken(printed: String, today: LocalDate): Option[LocalDateTime] =
    UkPrintedDay.spokenSlot(OrdinalOf.replaceAllIn(printed, " ").plain, today)

  /** The excerpt's text under each of its headings. */
  private def sectionsOf(html: String): Map[String, String] =
    Jsoup.parseBodyFragment(html).body.children.asScala.foldLeft((Option.empty[String], Map.empty[String, String])) {
      case ((_, found), heading) if heading.tagName == "h4" => (Some(heading.text.plain), found)
      case ((Some(name), found), block)                      => (Some(name), found.updated(name, (found.getOrElse(name, "") + " " + block.text.plain).plain))
      case (state, _)                                        => state
    }._2
}
