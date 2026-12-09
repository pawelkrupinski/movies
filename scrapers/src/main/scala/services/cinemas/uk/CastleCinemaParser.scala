package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, FilmDetail, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure reading of a Castle Cinema site (Castle Sidcup `castlesidcup.com`, Castle Hackney `thecastlecinema.com`: one platform,
 * captured 2026-12-04):
 *
 *  - `/calendar/`: EVERY performance the venue has on sale as a tile per programme and day (Sidcup: 148 performances of 28
 *    programmes, to 2027-05-25), each `a.performance-button` carrying its `data-start-time` (ISO, the venue's wall clock), its
 *    booking page (`/bookings/<id>/`), its screen and, in `data-filters`, the access screening it is ("audio-described",
 *    "hard-of-hearing", "parent-baby"). A tile also has the certificate (the BBFC image), the poster and the synopsis. A
 *    performance already off sale (the day's earlier ones) is no listing;
 *  - a programme's page (`/programme/<id>/<slug>/`): the running time and year ("155 mins", "2021": the film's own), the
 *    "Starring" and "Director" lines, the whole synopsis and the trailer (a YouTube link); read once a film by
 *    [[detail]], never by the scrape.
 */
object CastleCinemaParser {

  private final case class Slot(programme: String, tile: Element, dateTime: LocalDateTime, booking: Option[String], format: List[String], room: Option[String]) extends BookedScreening {
    override def showtime: Showtime = Showtime(dateTime, booking, room, format)
  }

  /** The venue's films with their performances within the horizon of `today`. */
  def films(calendar: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val tiles = Jsoup.parse(calendar, base).select("div.programme-tile[data-prog-id]").asScala.toSeq
    require(tiles.nonEmpty, s"no programme tiles on $base/calendar/ — the template changed")
    val slots = for {
      tile   <- tiles
      button <- tile.select("a.performance-button").asScala.toSeq if !button.hasClass("inactive")
      start  <- TimeValue.of(LocalDateTime.parse(button.attr("data-start-time"))).toSeq if ScrapeHorizon.includes(today)(start.toLocalDate)
    } yield Slot(tile.attr("data-prog-id"), tile, start, Some(button.attr("abs:href")).filter(_.nonEmpty), filters(button), Option(button.selectFirst("span.screen")).map(_.text.trim).filter(_.nonEmpty))
    SlotsToMovies.fold(slots, _.programme, _.showtime)((_, group, showtimes) => movie(group.first.tile, showtimes, cinema))
  }

  private def movie(tile: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val link = Option(tile.selectFirst("div.tile-name a, div.tile-img a")).map(_.attr("abs:href")).filter(_.nonEmpty)
    CinemaMovie(
      movie     = Movie(title = Option(tile.selectFirst("div.tile-name h1")).map(_.text.collapsedSpaces).getOrElse("")),
      cinema    = cinema,
      posterUrl = Option(tile.selectFirst("img.film-poster")).flatMap(img => original(img.attr("src"))),
      filmUrl   = link,
      synopsis  = Option(tile.selectFirst("div.tile-subname")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(tile.selectFirst("div.bbfc img")).map(_.attr("alt").stripPrefix("BBFC").trim).flatMap(AgeRating.normalize))
  }

  /** What a programme's page adds: running time, the film's year, people, the whole synopsis and the trailer. */
  def detail(page: String): FilmDetail = {
    val doc = Jsoup.parse(page)
    def line(label: String): Seq[String] = doc.select("div.meta-line").asScala.toSeq.find(_.text.startsWith(label)).toSeq
      .flatMap(meta => ScraperParse.commaItems(meta.text.stripPrefix(label).stripPrefix(" :").stripPrefix(":").trim))
    FilmDetail(
      synopsis       = Option(doc.selectFirst("span.film-synopsis")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      cast           = line("Starring"),
      director       = Option(doc.selectFirst("span.film-director")).toSeq.flatMap(span => ScraperParse.commaItems(span.text)),
      runtimeMinutes = Option(doc.selectFirst("div.film-duration")).flatMap(div => ScraperParse.minutesIn(div.text)),
      releaseYear    = Option(doc.selectFirst("div.film-year")).flatMap(div => div.text.trim.toIntOption),
      trailerUrl     = Option(doc.selectFirst("a.venobox[href*=youtube]")).map(_.attr("href")).filter(_.nonEmpty))
  }

  /** The access screening a performance is: "audio-described" as "Audio Described". */
  private def filters(button: Element): List[String] =
    button.attr("data-filters").split("""[\s,]+""").toList.filter(_.nonEmpty).map(_.split('-').map(_.capitalize).mkString(" "))

  /** The poster's own address inside the image proxy's `.../q_auto/<url>` path, which names the original last. */
  private def original(proxied: String): Option[String] = proxied.split("q_auto/").lastOption.filter(_.startsWith("http"))
}
