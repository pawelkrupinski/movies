package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of the Market Hall Cinema, Brynmawr's own site (an ASP.NET site, captured 2026-12-07). Its Show Times page is the week's
 * programme: a heading for each day ("Monday 7 December", no year), then a block for each film showing that day with its poster, event
 * page link (`/event/hexed/01779`), certificate (the badge's file name, `cert_2/bbfcpg_rgb.png`), running time and a line for each
 * screening ("5.00PM - Screen One", with a note beside it such as "Subtitled HoH" or "AFS Screening"). The tickets are sold at the box
 * office, so there is no booking link. The Coming Soon page lists only a poster and an opening day for films that have no times yet
 * ("Sorry, this event is not currently showing"), so it adds no showing. An event's own page adds the synopsis and the trailer ([[detail]]).
 */
object MarketHallBrynmawrParser {

  private val Runtime = """Running Time\s*:?\s*(\d+\s*mins?)""".r
  private val Badge = """bbfc([a-z0-9]+)_""".r

  private final case class Slot(title: String, dateTime: LocalDateTime, room: Option[String], format: List[String], block: Element)

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page  = Jsoup.parse(html, base + "/")
    val items = page.select("div.film-date-list, div[id$=pnlVisible]").asScala.toSeq
    require(items.exists(_.hasClass("film-date-list")), s"$base/show-times has no days: the site changed")
    val slots = daysWithBlocks(items, today).flatMap { case (day, block) => slotsOf(block, day) }
    SlotsToMovies.fold(slots, _.title, slot => Showtime(slot.dateTime, None, slot.room, slot.format))((title, group, showtimes) => filmOf(title, group.first.block, cinema, showtimes))
  }

  /** Each film block paired with the day heading above it, from `today`, within the horizon. */
  private def daysWithBlocks(items: Seq[Element], today: LocalDate): Seq[(LocalDate, Element)] =
    items.foldLeft((Option.empty[LocalDate], Vector.empty[(LocalDate, Element)])) {
      case ((_, blocks), heading) if heading.hasClass("film-date-list") => (UkPrintedDay.Pattern.findFirstMatchIn(heading.text).flatMap(UkPrintedDay.date(_, today)), blocks)
      case ((day, blocks), block)                                      => (day, blocks ++ day.filter(ScrapeHorizon.includes(today)).filter(!_.isBefore(today)).map(_ -> block))
    }._2

  private def slotsOf(block: Element, day: LocalDate): Seq[Slot] = {
    val title = block.selectFirst(".film-title-list").text.plain
    block.select("div.showtimeline").asScala.toSeq.flatMap { line =>
      UkPrintedTime.first(line.ownText).map { time =>
        Slot(title, day.atTime(time), room(line.ownText), line.select("span").asScala.map(_.text.plain).filter(_.nonEmpty).toList, block)
      }
    }
  }

  /** "5.00PM - Screen One": the screen after the dash. */
  private def room(line: String): Option[String] = line.split("-", 2).drop(1).headOption.map(_.plain).filter(_.nonEmpty)

  private def filmOf(title: String, block: Element, cinema: Cinema, showtimes: Seq[Showtime]): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = runtimeOf(block)),
      cinema    = cinema,
      posterUrl = Option(block.selectFirst("img.film-picture-large")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Option(block.selectFirst("a[href*=/event/]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = certificate(block))

  /** "Running Time : 110 mins" (on the Show Times page its paragraph tag is malformed, so it is read off the block's text). */
  private def runtimeOf(scope: Element): Option[Int] = Runtime.findFirstMatchIn(scope.text).map(_.group(1).nn).flatMap(_.hoursAndMinutes) // `.nn`: the group is mandatory

  private def certificate(scope: Element): Option[String] =
    scope.select("img[src*=/cert_]").asScala.flatMap(img => Badge.findFirstMatchIn(img.attr("src"))).headOption.map(_.group(1).nn).flatMap(AgeRating.normalize) // `.nn`: the group is mandatory

  /** An event's own page: the synopsis (the paragraph after the days) and the trailer, and the running time and certificate again. */
  def detail(html: String): FilmDetail = {
    val page = Jsoup.parse(html)
    FilmDetail(
      synopsis       = page.select("div.col-md-6 > p").asScala.map(_.text.plain).find(text => text.nonEmpty && !text.startsWith("Running Time")),
      runtimeMinutes = runtimeOf(page),
      trailerUrl     = Option(page.selectFirst("iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating      = certificate(page))
  }
}
