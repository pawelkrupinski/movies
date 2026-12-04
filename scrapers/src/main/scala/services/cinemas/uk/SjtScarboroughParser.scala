package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reading of the Stephen Joseph Theatre's own site (`sjt.uk.com`, captured 2026-12-04), films only:
 *
 *  - `/events`: every event of the theatre, each an `<article datatype="...">` (theatre 19, cinema 19, event 11, music 7,
 *    comedy 5 ...); only `datatype="cinema"` is a screening. A card has its page, featured image and the title with its
 *    certificate ("Ghosts: The Possession of Button House (PG)");
 *  - an event's page: EVERY showing (the "Dates & Tickets" rows, each booking link carrying its `data-analytics-showing-date`
 *    and `-time` in ISO), the synopsis, the running time ("1h 37m"), the "Director: ..." credit and the trailer (a YouTube
 *    embed). A repertory title names its year ("Home Alone (1990) (PG)", the film's own). It offers no cast, country or genre.
 */
object SjtScarboroughParser {

  /** One cinema event of the programme: its page's path, title (certificate removed), certificate and featured image. */
  final case class Card(path: String, title: String, certificate: Option[String], posterUrl: Option[String])

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    override def format: List[String] = Nil
  }

  /** The trailing certificate of a card's title, with the year a repertory title may put before it: "(PG)", "(U)", "(1990, PG)". */
  private val Certified = """\s*\((?:(\d{4}),\s*)?(U|PG|12A?|15|18)\)\s*$""".r
  private val TitleYear = """\((\d{4})\)""".r
  /** A running time as the page writes it: "1h 37m", or "1h 45" with its "m" left off, or "50m". */
  private val HoursMinutes = """(\d+)h(?:\s*(\d+)m?)?""".r
  private val OnlyMinutes  = """(\d+)m""".r

  /** The cinema events of the programme. */
  def cards(events: String, base: String): Seq[Card] = {
    val articles = Jsoup.parse(events, base).select("article[datatype]").asScala.toSeq
    require(articles.nonEmpty, s"no events on $base/events — the template changed")
    articles.filter(_.attr("datatype") == "cinema").flatMap { article =>
      for {
        link  <- Option(article.selectFirst("h3 a[href]"))
        name   = link.text.collapsedSpaces if name.nonEmpty
      } yield Card(link.attr("href"), titleOf(name), Certified.findFirstMatchIn(name).map(_.group(2)),
                   Option(article.selectFirst("img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty))
    }
  }

  /** The title without its certificate, keeping the year "(1990, PG)" names as "(1990)". */
  private def titleOf(name: String): String =
    Certified.findFirstMatchIn(name).fold(name)(m => name.substring(0, m.start) + Option(m.group(1)).fold("")(year => s" ($year)"))

  /** The event's showings and details off its page; none with no showing on sale within the horizon of `today`. */
  def film(card: Card, page: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc   = Jsoup.parse(page, url)
    val slots = for {
      link <- doc.select("a[data-analytics-showing-date]").asScala.toSeq
      day  <- scala.util.Try(LocalDate.parse(link.attr("data-analytics-showing-date"))).toOption.toSeq if ScrapeHorizon.includes(today)(day)
      time <- scala.util.Try(LocalTime.parse(link.attr("data-analytics-showing-time"))).toOption.toSeq
    } yield Slot(day.atTime(time), Some(link.attr("abs:href")).filter(_.nonEmpty))
    if (slots.isEmpty) None
    else SlotsToMovies.fold(slots, _ => card.title, _.showtime)((_, _, showtimes) => movie(card, doc, url, showtimes, cinema)).headOption
  }

  private def movie(card: Card, doc: org.jsoup.nodes.Document, url: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val facts = doc.select("div.max-w-md span.text-brand-blue").asScala.map(_.text.trim)
    CinemaMovie(
      movie      = Movie(title = card.title, runtimeMinutes = facts.flatMap(runtime).headOption, releaseYear = TitleYear.findFirstMatchIn(card.title).map(_.group(1).toInt)),
      cinema     = cinema,
      posterUrl  = card.posterUrl,
      filmUrl    = Some(url),
      synopsis   = Some(doc.select("div#about ~ div.prose p, div.prose-purple p").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).distinct.mkString("\n\n")).filter(_.nonEmpty),
      director   = doc.select("div.col-span-6 p").asScala.map(_.text.trim).find(_.startsWith("Director:")).toSeq.flatMap(_.stripPrefix("Director:").split(",| and ").toSeq).map(_.trim).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = Option(doc.selectFirst("iframe[src*=youtube]")).map(_.attr("src").trim).filter(_.nonEmpty),
      ageRating  = card.certificate.flatMap(AgeRating.normalize))
  }

  private def runtime(text: String): Option[Int] = text match {
    case HoursMinutes(hours, minutes) => Some(hours.toInt * 60 + Option(minutes).fold(0)(_.toInt))
    case OnlyMinutes(minutes)         => Some(minutes.toInt).filter(_ > 0)
    case _                            => None
  }
}
