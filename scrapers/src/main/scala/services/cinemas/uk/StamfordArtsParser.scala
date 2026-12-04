package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, Period}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeDates, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reading of Stamford Arts Centre's cinema (`stamfordartscentre.com`, captured 2026-12-04):
 *
 *  - `/whats-on/cinema/`: a card per film or event cinema (9 a page, 22 in all), the next page named by the `#page-nav` link
 *    an infinite scroll follows (`?page=2`; the last page has none). The cards carry only a rough date text ("Tues 8 - Wed 9 &
 *    Sat 12 Dec"), so each card's page is the film's schedule;
 *  - `/whats-on/all-shows/<slug>/<id>`: EVERY day and time of the film with its booking link (`/bookevent/<slug>/<id>`; the
 *    page prints "13 December" with no year, resolved forward from today), and its details: certificate, poster, trailer, the
 *    credits line ("Dir: Javier Calvo, Javier Ambrossi | Spain, France | 2026 | 159 mins | Subtitled": director, countries,
 *    year, running time), the cast line and the synopsis. Event cinema has no credits line, only an "Approximate runtime".
 *    It offers no genre and no original title.
 */
object StamfordArtsParser {

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    override def format: List[String] = Nil
  }

  private val Day      = """(\d{1,2})\s+([A-Za-z]+)""".r
  private val HoursMin = """(\d+)\s*h\s*(\d+)\s*min""".r
  private val Minutes  = """(\d+)\s*min""".r

  /** The film pages a listing page links, in order. */
  def paths(listing: String, base: String): Seq[String] = {
    val cards = Jsoup.parse(listing, base).select("li.Exhib h2 a[href]").asScala.toSeq
    cards.map(_.attr("href")).filter(_.nonEmpty).distinct
  }

  /** The listing's next page (`#page-nav a`), none on the last. */
  def nextPage(listing: String): Option[String] =
    Option(Jsoup.parse(listing).selectFirst("#page-nav a[href]")).map(_.attr("href")).filter(_.nonEmpty)

  /** Whether the listing page holds any card: a template change must fail the scrape, not read as an empty programme. */
  def requireCards(listing: String, base: String): Unit =
    require(Jsoup.parse(listing, base).select("li.Exhib").size > 0 || nextPage(listing).isDefined, s"no film cards on $base/whats-on/cinema/ — the template changed")

  /** The film's showings and details off its page; none when nothing is on sale within the horizon of `today`. */
  def film(page: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc   = Jsoup.parse(page, url)
    val slots = for {
      row  <- doc.select("ul.list_ticket > li").asScala.toSeq
      date <- day(row, today).toSeq if ScrapeHorizon.includes(today)(date)
      time <- row.select("span.TimeSpan").asScala.flatMap(span => ScrapeClock.meridiemClockIn(span.text)).headOption.toSeq
    } yield Slot(date.atTime(time), Some(row.select("div.bookBtn_RT a[href]").attr("abs:href")).filter(_.nonEmpty))
    val title = Option(doc.selectFirst("div.sliderTitle h2")).map(_.ownText.collapsedSpaces).filter(_.nonEmpty)
    title.filter(_ => slots.nonEmpty).flatMap(name => SlotsToMovies.fold(slots, _ => name, _.showtime)((_, _, showtimes) => movie(name, doc, url, showtimes, cinema)).headOption)
  }

  private def day(row: Element, today: LocalDate): Option[LocalDate] =
    Day.findFirstMatchIn(row.select("span.DateSpan > span").asScala.lastOption.map(_.text).getOrElse("")).flatMap { m =>
      for {
        month <- ScrapeDates.englishMonth(m.group(2))
        md    <- ScrapeDates.monthDay(m.group(1).toInt, month)
        date  <- ScrapeDates.upcomingDate(md, today, Period.ZERO)
      } yield date
    }

  private def movie(title: String, doc: Document, url: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val paragraphs = doc.select("div.descriptionTabs > p").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
    val credits    = paragraphs.find(_.startsWith("Dir:")).toSeq.flatMap(_.split('|').toSeq.map(_.trim))
    CinemaMovie(
      movie      = Movie(
        title          = title,
        runtimeMinutes = credits.flatMap(ScraperParse.minutesIn).headOption.orElse(approximateRuntime(doc)),
        releaseYear    = credits.find(_.matches("""\d{4}""")).map(_.toInt),
        countries      = credits.drop(1).takeWhile(!_.matches("""\d{4}""")).flatMap(ScraperParse.commaItems)),
      cinema     = cinema,
      posterUrl  = Option(doc.selectFirst("#mainImageBox img")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(url),
      synopsis   = Some(paragraphs.filterNot(p => p.startsWith("Dir:") || p.startsWith("Cast |")).takeWhile(!_.startsWith("ACCESSIBILITY")).mkString("\n\n")).filter(_.nonEmpty),
      cast       = paragraphs.find(_.startsWith("Cast |")).toSeq.flatMap(_.stripPrefix("Cast |").split(",").toSeq).map(_.trim).filter(_.nonEmpty),
      director   = credits.headOption.toSeq.flatMap(_.stripPrefix("Dir:").split(",").toSeq).map(_.trim).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = Option(doc.selectFirst("#mainVideoBox iframe[src]")).map(_.attr("src")).filter(_.nonEmpty),
      ageRating  = Option(doc.selectFirst("div.sliderTitle img.film_rating")).map(_.attr("alt")).flatMap(AgeRating.normalize))
  }

  /** "Run Time: 159 mins" or event cinema's "Approximate runtime: 2h 20min / 140min": the last figure in minutes. */
  private def approximateRuntime(doc: Document): Option[Int] =
    doc.select("div.currentRate p").asScala.map(_.text).find(_.toLowerCase(Locale.ROOT).contains("run")).flatMap { text =>
      HoursMin.findFirstMatchIn(text.split('/').last).map(m => m.group(1).toInt * 60 + m.group(2).toInt)
        .orElse(Minutes.findAllMatchIn(text).toSeq.lastOption.map(_.group(1).toInt)).filter(_ > 0)
    }
}
