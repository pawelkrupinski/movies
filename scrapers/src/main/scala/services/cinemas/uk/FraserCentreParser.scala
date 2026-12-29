package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of The Fraser Centre's "Films & Live Events" page (Tranent, a WordPress page, captured 2026-12-06): a row for each
 * film, concert, panto or music night, its heading with the title and its certificate ("Wicker (15)")
 * and one line a screening ("Thursday 10th December 10.30am"), then the prices and, for a film, "Running Time ...". Beside the heading
 * are the poster (left) and the trailer (right); under it the synopsis and, on some, "WatchWord Smart Glasses accessible". A row with
 * a running time is a screening (events with no running time, such as the choir and the Boogie and Brew, are not films); the
 * days print no year, so each is placed in the year its weekday falls in ([[UkPrintedDay]]). The box office is TicketSource, which is blocked
 * to us, so its link stays the booking link and is never fetched.
 */
object FraserCentreParser {

  private val Billed  = """^(.*?)\s*\((U|PG|12A?|15|18|R18)\)$""".r
  private val Runtime = """(?i)^running time\s*(.*)$""".r

  private final case class Slot(title: String, dateTime: LocalDateTime, booking: Option[String], format: List[String], row: Element) extends BookedScreening

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val rows  = Jsoup.parse(html, base + "/").select("div.vc_row").asScala.toSeq.filter(element => Option(element.selectFirst("h2.vc_custom_heading")).isDefined)
    require(rows.nonEmpty, s"$base/films-live-events has no programme rows: the site changed")
    val slots = rows.flatMap(slotsOf(_, today))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => filmOf(title, group.first.row, cinema, showtimes))
  }

  /** A row's lines: the heading's title, then its dated lines, prices and running time. */
  private def linesOf(row: Element): Seq[String] = {
    val heading = row.selectFirst("h2.vc_custom_heading").clone
    heading.select("br").after("\\n")
    heading.wholeText.split("\\n").toSeq.map(_.plain).filter(_.nonEmpty)
  }

  private def billedTitle(line: String): (String, Option[String]) = line match {
    case Billed(title, certificate) => (title.nn.plain, AgeRating.normalize(certificate.nn.toUpperCase(Locale.ROOT))) // `.nn`: the pattern's groups bound here are mandatory
    case other                      => (other, None)
  }

  private def slotsOf(row: Element, today: LocalDate): Seq[Slot] = {
    val lines = linesOf(row)
    lines match {
      case billed +: later if lines.exists(Runtime.matches) =>
        val title   = billedTitle(billed)._1
        val booking = Option(row.selectFirst("a[href*=ticketsource.com]")).map(_.attr("abs:href")).filter(_.nonEmpty)
        val format  = if row.text.contains("Smart Glasses accessible") then List("WatchWord Smart Glasses") else Nil
        later.flatMap(UkPrintedDay.spokenSlot(_, today)).filter(dateTime => ScrapeHorizon.includes(today)(dateTime.toLocalDate)).map(Slot(title, _, booking, format, row))
      case _ => Nil
    }
  }


  private def filmOf(title: String, row: Element, cinema: Cinema, showtimes: Seq[Showtime]): CinemaMovie = {
    val lines = linesOf(row)
    CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = lines.collectFirst { case Runtime(text) => text.nn }.flatMap(_.hoursAndMinutes)), // `.nn`: the bound group is mandatory
      cinema     = cinema,
      posterUrl  = Option(row.selectFirst("img.vc_single_image-img")).map(_.attr("abs:src")).filter(_.nonEmpty),
      synopsis   = Some(row.select(".section__content p").asScala.map(_.text.plain).filter(text => text.nonEmpty && !text.contains("Smart Glasses accessible")).mkString("\n\n")).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = Option(row.selectFirst("iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = lines.headOption.flatMap(billed => billedTitle(billed)._2))
  }
}
