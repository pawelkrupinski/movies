package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of The Royalty, Bowness-on-Windermere's films page (a WordPress page, captured 2026-12-07): a block for each film with
 * its title, certificate (the badge's file name, `ratings/12a.svg`), synopsis, "Director:", "Cast:" and "Running time:" lines, a trailer
 * link and the poster, then a section for each day ("Monday 7 December 2026", the year printed) and a button for each showing, whose
 * `data-film` repeats the title, the day and the 24-hour time. The buttons open a ticket modal, so there is no booking link of the
 * showing's own: the film's block on the page is the link. The venue's other events (music, comedy, theatre) are another page and not
 * films. A synopsis that opens with the title and a year in brackets ("Home Alone (1990) follows ...") names the film's production year.
 */
object RoyaltyBownessParser {

  private val Showing = """(?:Monday|Tuesday|Wednesday|Thursday|Friday|Saturday|Sunday)\s+\d{1,2}\s+[A-Za-z]+\s+20\d\d\s+(\d{1,2}):(\d{2})\s*$""".r
  private val Day     = UkPrintedDay.Pattern
  private val Badge   = """ratings/([a-z0-9]+)\.svg""".r

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val blocks = Jsoup.parse(html, base + "/").select("div.film").asScala.toSeq
    require(blocks.nonEmpty, s"$base/films has no film blocks: the site changed")
    blocks.flatMap(filmOf(_, base, cinema, today))
  }

  private def filmOf(block: Element, base: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val title     = block.selectFirst("h3").text.plain
    val showtimes = block.select("a[data-screening]").asScala.toSeq.flatMap(showing(_, today))
      .filter(at => ScrapeHorizon.includes(today)(at.toLocalDate)).distinct.sorted.map(Showtime(_, None, None, Nil))
    val synopsis  = Option(block.selectFirst("""div[class*="text-[14px]"]""")).map(_.text.plain).filter(_.nonEmpty)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = line(block, "Running time").flatMap(_.hoursAndMinutes), releaseYear = synopsis.flatMap(yearOf(title, _))),
      cinema     = cinema,
      posterUrl  = Option(block.selectFirst("img.wp-post-image")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(s"$base/films/#${block.id}"),
      synopsis   = synopsis,
      cast       = people(block, "Cast"),
      director   = people(block, "Director"),
      showtimes  = showtimes,
      trailerUrl = Option(block.selectFirst("a[data-modal-toggle=trailer-modal]")).map(_.attr("data-url")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = Option(block.selectFirst("img[src*=/ratings/]")).flatMap(img => Badge.findFirstMatchIn(img.attr("src"))).map(_.group(1).toUpperCase)))
  }

  /** A button's showing: its `data-film` ends with the printed day (a year included) and the 24-hour time. */
  private def showing(button: Element, today: LocalDate): Option[LocalDateTime] = {
    val printed = button.attr("data-film")
    for {
      day  <- Day.findFirstMatchIn(printed)
      date <- UkPrintedDay.date(day, today)
      time <- Showing.findFirstMatchIn(printed)
    } yield date.atTime(time.group(1).toInt, time.group(2).toInt)
  }

  private def line(block: Element, label: String): Option[String] =
    block.select("strong").asScala.find(_.text.plain == s"$label:").map(_.parent.ownText.plain).filter(_.nonEmpty)

  private def people(block: Element, label: String): Seq[String] =
    line(block, label).toSeq.flatMap(_.split(",")).map(_.plain).filter(_.nonEmpty)

  /** The year in brackets straight after the title the synopsis opens with. */
  private def yearOf(title: String, synopsis: String): Option[Int] =
    s"""(?i)^${java.util.regex.Pattern.quote(title)}\\s*\\((\\d{4})\\)""".r.findFirstMatchIn(synopsis).map(_.group(1).toInt)
}
