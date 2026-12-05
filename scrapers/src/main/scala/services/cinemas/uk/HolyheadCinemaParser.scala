package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.JsValue
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScrapeRuntime}
import tools.JsonLdNodes
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of the Empire Cinema Holyhead's own site (`www.holyheadcinema.co.uk`, its listings generated twice a day from the box
 * office Internet Ticketing `EMPHOL`), captured 2026-12-05:
 *
 *  - the what's-on, coming-soon and events pages link each film's page (`/films/<slug>/`), a coming-soon film's too;
 *  - a film's page holds a `Movie` JSON-LD node (name, poster, `PT99M` duration, `BBFC PG` content rating, description) and every
 *    screening the film has: a time button `a.pill[data-start]` a screening, the local time as `2026-12-05T12:30`, linking the
 *    site's own `/book/<id>/`.
 *
 * The site states no director, cast, genre, trailer or year.
 */
object HolyheadCinemaParser {

  /** The film pages a listing page links, once each, in page order. */
  def filmUrls(html: String, base: String): Seq[String] =
    Jsoup.parse(html, base).select("a[href^=/films/]").asScala.map(_.attr("abs:href")).filter(_.nonEmpty).toSeq.distinct

  /** The film as the venue lists it from its page: None when no screening is on sale within the horizon of `today`. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page  = Jsoup.parse(html, url)
    val movie = JsonLdNodes.of(page).ofType("Movie").headOption
    for {
      node  <- movie
      title <- text(node, "name").map(_.collapsedSpaces).filter(_.nonEmpty)
      shown  = showtimes(page, today) if shown.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = text(node, "duration").flatMap(ScrapeRuntime.isoDurationMinutes(_))),
      cinema    = cinema,
      posterUrl = text(node, "image").filter(_.nonEmpty),
      filmUrl   = Some(url),
      synopsis  = text(node, "description").map(_.collapsedSpaces).filter(_.nonEmpty),
      showtimes = shown,
      ageRating = text(node, "contentRating").flatMap(rating => AgeRating.normalize(rating.stripPrefix("BBFC").trim)))
  }

  private def text(node: JsValue, field: String): Option[String] = (node \ field).asOpt[String]

  private def showtimes(page: org.jsoup.nodes.Document, today: LocalDate): Seq[Showtime] =
    page.select("a.pill[data-start][href]").asScala.toSeq.flatMap { pill =>
      Try(LocalDateTime.parse(pill.attr("data-start"))).toOption.filter(start => ScrapeHorizon.includes(today)(start.toLocalDate))
        .map(start => Showtime(dateTime = start, bookingUrl = Some(pill.attr("abs:href"))))
    }.distinct.sortBy(_.dateTime)
}
