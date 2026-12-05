package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeDates, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reading of Queen's Film Theatre's own site (`queensfilmtheatre.com`, a Vista CMS, captured 2026-12-04):
 *
 *  - `/whats-on/all-films`: a card per film of the programme, each with its film page, poster and the runs it shows on
 *    ("20 November 2026 until 05 December 2026 , 21 December 2026"). The last day of the runs says whether a film is still
 *    to come, so a film already finished is not asked for;
 *  - a film's page (`/whats-on/<slug>`): EVERY day the film shows (the site's day pages and its "at a glance" list stop two
 *    weeks out, 41 of 60 films run past them), each time with its booking link (`/cart/addBooking/<session>`), and the
 *    film's details: certificate, year (the film's own, 1964 for A Fistful of Dollars), genre, director(s), country, running
 *    time ("2HR 4MINS"), the synopsis and the trailer. It offers no cast list and no screening room; the language and the
 *    writers have no field in the model.
 */
object QftBelfastParser {

  /** One film of the programme: its page's path, its card's title and poster, and the last day of its runs. */
  final case class Card(path: String, title: String, posterUrl: Option[String], lastDay: LocalDate)

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    override def format: List[String] = Nil
  }

  private val Day     = """(\d{1,2})\s+([A-Za-z]+)\s+(\d{4})""".r
  private val Runtime = """(?i)(?:(\d+)\s*HR)?\s*(?:(\d+)\s*MINS?)?""".r

  /** The programme's cards whose runs reach `today`. */
  def cards(allFilms: String, base: String, today: LocalDate): Seq[Card] = {
    val cards = Jsoup.parse(allFilms, base).select("div.filmCardContainer").asScala.toSeq
    require(cards.nonEmpty, s"no film cards on $base/whats-on/all-films — the template changed")
    cards.flatMap { card =>
      for {
        title <- Option(card.selectFirst("h3")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
        path  <- Option(card.selectFirst("div.moreInfo a")).map(_.attr("href")).filter(_.nonEmpty)
        last  <- Option(card.selectFirst("div.nextshowing")).flatMap(runs => days(runs.text).maxOption) if !last.isBefore(today)
      } yield Card(path, title, Option(card.selectFirst("div.cardImage")).flatMap(poster(base)), last)
    }
  }

  /** The film's showings and details off its page; none when it has no screening within the horizon. */
  def film(card: Card, page: String, base: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc   = Jsoup.parse(page, base + card.path)
    val rows  = Option(doc.selectFirst("div.showTimesDetailContainer")).toSeq.flatMap(_.select("div.row").asScala)
    val slots = for {
      row  <- rows
      day  <- row.select("div.col-xs-6").asScala.headOption.flatMap(cell => days(cell.text).headOption).toSeq if ScrapeHorizon.includes(today)(day)
      link <- row.select("a.timeTag").asScala
      time <- ScrapeClock.meridiemClockIn(link.text).toSeq
    } yield Slot(day.atTime(time), Some(link.attr("abs:href")).filter(_.nonEmpty))
    if (slots.isEmpty) None
    else SlotsToMovies.fold(slots, _ => card.title, _.showtime)((_, _, showtimes) => movie(card, doc, showtimes, cinema)).headOption
  }

  private def movie(card: Card, doc: Document, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val info = doc.select("div.otherInfoContainer").asScala.headOption.toSeq.flatMap(_.select("div").asScala).flatMap { row =>
      for { label <- Option(row.selectFirst("span.title")); value <- Option(row.selectFirst("span.info")) } yield label.text.trim -> value.text.collapsedSpaces
    }.toMap
    CinemaMovie(
      movie     = Movie(
        title          = card.title,
        runtimeMinutes = info.get("Running Time").flatMap(runtime),
        releaseYear    = info.get("Year").flatMap(_.toIntOption),
        countries      = info.get("Country").toSeq.flatMap(ScraperParse.commaItems),
        genres         = info.get("Genre").toSeq.flatMap(ScraperParse.commaItems)),
      cinema    = cinema,
      posterUrl = card.posterUrl,
      filmUrl   = Some(doc.location).filter(_.nonEmpty),
      synopsis  = synopsis(doc),
      director  = info.get("Director(s)").toSeq.flatMap(ScraperParse.commaItems),
      showtimes = showtimes,
      trailerUrl = Option(doc.selectFirst("[data-youtube]")).map(_.attr("data-youtube")).filter(_.nonEmpty),
      ageRating = info.get("Certificate").flatMap(AgeRating.normalize).filter(services.titles.BbfcCertificate.Public.contains))
  }

  private def synopsis(doc: Document): Option[String] = {
    val parts = doc.select("p.filmIntro + p, div.filmDesc p").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty)
    Some(parts.distinct.mkString("\n\n")).filter(_.nonEmpty)
  }

  private def runtime(text: String): Option[Int] = text match {
    case Runtime(hours, minutes) => Some(Option(hours).map(_.toInt * 60).getOrElse(0) + Option(minutes).map(_.toInt).getOrElse(0)).filter(_ > 0)
    case _                       => None
  }

  private def poster(base: String)(image: Element): Option[String] =
    Option(image.attr("data-original")).filter(_.nonEmpty).map(path => if (path.startsWith("http")) path else base + path)

  private def days(text: String): Seq[LocalDate] =
    Day.findAllMatchIn(text).flatMap(m => ScrapeDates.englishMonth(m.group(2)).flatMap(month => scala.util.Try(LocalDate.of(m.group(3).toInt, month, m.group(1).toInt)).toOption)).toSeq
}
