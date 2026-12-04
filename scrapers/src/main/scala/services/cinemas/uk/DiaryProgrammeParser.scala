package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of a Diary programme site (the Star and Shadow Cinema's `starandshadow.org.uk` and the Cube Microplex's
 * `cubecinema.com` run the same software; captured 2026-12-04):
 *
 *  - `/programme/view/film/`: a card for each film event, linking its page. A film in the programme more than once is
 *    one event listing every date;
 *  - an event's page: its title, a credits line ("Bharat Nalluri, 2017, Canada / Ireland, 102 min, PG" or "Dir: Ted Kotcheff, Australia, 1971, 109 min, Cert: 18":
 *    director, year, countries, running time and certificate, each only where the venue typed it), EVERY showing ("Fri 4 December // 19:30",
 *    the year only past this one; a cancelled one is struck through), the booking link, the synopsis and the poster.
 *    It offers no cast, genre or original title.
 */
object DiaryProgrammeParser {

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    def format: List[String] = Nil
  }

  private val Showing  = (UkPrintedDay.Pattern.regex + raw"""\s*//\s*${ScrapeClock.ClockParts}""").r
  private val Trailer  = """https://www\.youtube\.com/embed/[\w-]+""".r
  private val Year     = """\b(1[89]\d\d|20\d\d)\b""".r
  private val Minutes  = """(?i)(\d+)\s*m(?:in|ins|ns|inutes)\b""".r
  private val Rating   = """(?i)(?:\bcert(?:ificate|\.)?\s*:?\s*(U|PG|12A?|15|18)\b|,\s*(U|PG|12A?|15|18)\s*$)""".r
  private val TitleYear = """\s*\((1[89]\d\d|20\d\d)\)\s*$""".r

  /** The event pages the listing links, each once, in its order. */
  def eventPaths(listing: String): Seq[String] = {
    val doc = Jsoup.parse(listing)
    require(doc.selectFirst("div.programme") != null, "Star and Shadow's film programme has no programme block — the site changed")
    doc.select("div.showing > a[href^=/programme/event/]").asScala.map(_.attr("href")).toSeq.distinct
  }

  /** The event's showings and details off its page; none when nothing is left on or after `today`. */
  def film(page: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc     = Jsoup.parse(page, url)
    val main    = Option(doc.selectFirst("div.grid-item--width3"))
    val heading = main.flatMap(m => Option(m.selectFirst("h3"))).map(_.text.plain).filter(_.nonEmpty)
    val booking = main.flatMap(m => Option(m.selectFirst("p.action a[href]"))).map(_.attr("abs:href"))
    val days    = main.toSeq.flatMap(showings(_, today))
    val slots   = days.map(day => Slot(day, booking.filter(_ => days.size == 1)))
    for { m <- main; name <- heading; if slots.nonEmpty } yield
      SlotsToMovies.fold(slots, _ => name, _.showtime)((_, _, showtimes) => movie(name, m, doc, page, url, showtimes, cinema)).head
  }

  /** The event's showings from `today` on, each cancelled one left out. */
  private def showings(main: Element, today: LocalDate): Seq[LocalDateTime] =
    Option(main.selectFirst("p.showings")).toSeq.flatMap(_.html.split("""<br\s*/?>""").toSeq).map(Jsoup.parse(_).text.plain)
      .filterNot(_.toLowerCase(java.util.Locale.ROOT).contains("cancelled"))
      .flatMap(line => Showing.findFirstMatchIn(line).flatMap(m => UkPrintedDay.date(m, today).zip(ScrapeClock.clockAt(m, 5)).headOption))
      .collect { case (day, time) if ScrapeHorizon.includes(today)(day) => day.atTime(time) }

  private def movie(heading: String, main: Element, doc: Document, html: String, url: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val info     = Option(main.selectFirst("p.info")).map(_.text.plain).filter(isCredits)
    val titleYear = TitleYear.findFirstMatchIn(heading).map(_.group(1).toInt)
    val title    = TitleYear.replaceFirstIn(heading, "")
    CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = info.flatMap(minutes), releaseYear = info.flatMap(i => Year.findFirstIn(i).map(_.toInt)).orElse(titleYear),
        countries = info.toSeq.flatMap(countries), rawTitle = Some(heading).filter(_ != title)),
      cinema     = cinema,
      posterUrl  = Option(doc.selectFirst("div.event_image a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      filmUrl    = Some(url),
      synopsis   = Some(synopsis(main)).filter(_.nonEmpty),
      director   = info.toSeq.flatMap(director),
      showtimes  = showtimes,
      trailerUrl = Trailer.findFirstIn(html),
      ageRating  = info.flatMap(Rating.findFirstMatchIn(_)).flatMap(m => AgeRating.normalize(Option(m.group(1)).getOrElse(m.group(2)))))
  }

  /** Whether the line is a credits line, not a tagline: it names a running time, a certificate or a director, and is no double bill's two lines. */
  private def isCredits(line: String): Boolean =
    !line.contains("//") && (Minutes.findFirstIn(line).isDefined || Rating.findFirstIn(line).isDefined || line.matches("""(?i)^dirs?\b.*"""))

  private def minutes(info: String): Option[Int] = Minutes.findFirstMatchIn(info).map(_.group(1).toInt).filter(_ > 0)

  /** "Dir: Billy Wilder, 1953, …": the names before the first comma, when no digit is in them and a year follows. */
  private def director(info: String): Seq[String] =
    info.split(",", 2).toSeq match {
      case Seq(names, rest) if Year.findFirstIn(rest).isDefined && !names.exists(_.isDigit) =>
        names.replaceFirst("""(?i)^dir(?:s|ected by)?[.:]?\s*""", "").split("""\s+&\s+""").toSeq.map(_.trim).filter(_.nonEmpty)
      case _ => Nil
    }

  /** The comma items of the line that name a country ("Canada / Ireland", "USA", "UK"), wherever they stand beside the year. */
  private def countries(info: String): Seq[String] =
    ScraperParse.commaItems(info.replaceAll("""(\d{4})\.\s""", "$1, ")).flatMap(_.split("/").toSeq).map(_.trim.stripSuffix(".")).filter(place => CountryNames.isCountry(place) || place == "UK")

  /** The event's description paragraphs. */
  private def synopsis(main: Element): String =
    main.select("div.copy p").asScala.toSeq.flatMap(ScraperParse.blockLinesOf).mkString("\n\n")
}
