package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Element, TextNode}
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of Leigh Film Factory's own site (`leighfilmfactory.com`, captured 2026-12-04):
 *
 *  - `bo.php?cat=all`: a card for each film with its poster, certificate icon, every day on sale as a button ("Sunday 6th
 *    December at 2.00pm") linking the booking page, a trailer link and the film's page. Two pages, the second named by the first;
 *  - `film.php?id=N`: the film's year (in its heading), director, cast, genres, running time ("1 hour 53 minutes"), IMDb link
 *    (not carried: the model keeps no IMDb id from a venue), synopsis and the trailer embed. No country or original title.
 */
object LeighFilmFactoryParser {

  /** One film card of the box office: its showings and what the listing says of it, and the page holding the rest. */
  final case class Card(title: String, posterUrl: Option[String], ageRating: Option[String], trailer: Option[String], detailUrl: Option[String], showtimes: Seq[Showtime])

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening { def format: List[String] = Nil }

  private val Trailer  = """https://www\.youtube\.com/embed/[\w-]+""".r
  private val Heading  = """^(.*?)\s*(?:\((\d{4})\))?$""".r
  private val Hours    = """(?i)(\d+)\s*hours?""".r
  private val Minutes  = """(?i)(\d+)\s*minutes?""".r

  /** The page the listing names next. */
  def nextPage(listing: String): Option[String] =
    Option(Jsoup.parse(listing).selectFirst("div.pages a:containsOwn(next page)")).map(_.attr("href").stripPrefix("/")).filter(_.nonEmpty).map("/" + _)

  /** The listing's film cards with their showings from `today` on; a film with none is left out. */
  def cards(listing: String, origin: String, today: LocalDate): Seq[Card] = {
    val doc = Jsoup.parse(listing, origin + "/")
    require(doc.selectFirst("div.box-office-grid") != null, "Leigh Film Factory's box office has no film grid — the site changed")
    doc.select("div.box-office-grid > div.bo-right").asScala.toSeq.flatMap(card(_, today))
  }

  private def card(right: Element, today: LocalDate): Option[Card] = {
    val slots = right.select("a.btn-primary[href]").asScala.toSeq.flatMap { link =>
      UkPrintedDay.Pattern.findFirstMatchIn(link.text.plain).flatMap(m => UkPrintedDay.date(m, today).zip(ScrapeClock.meridiemClockIn(link.text.plain.substring(m.end))).headOption)
        .filter { case (day, _) => ScrapeHorizon.includes(today)(day) }
        .map { case (day, time) => Slot(day.atTime(time), Some(link.attr("abs:href"))) }
    }
    val poster = Option(right.previousElementSibling).flatMap(left => Option(left.selectFirst("img"))).map(_.attr("abs:src")).filter(_.nonEmpty)
    val trailer = Option(right.selectFirst("a:containsOwn(Watch Trailer)")).map(_.attr("abs:href")).filter(_.nonEmpty)
    val detail  = Option(right.selectFirst("a[href^=film.php]")).map(_.attr("abs:href"))
    titleOf(right).filter(_ => slots.nonEmpty).map(title => Card(title, poster, certificate(right), trailer, detail, slots.map(_.showtime)))
  }

  private def titleOf(block: Element): Option[String] =
    Option(block.selectFirst("div.bo-filmname-title")).map(_.ownText.plain).filter(_.nonEmpty)

  private def certificate(block: Element): Option[String] =
    Option(block.selectFirst("img.bo-small-cert")).map(_.attr("alt").stripPrefix("certificate ")).flatMap(AgeRating.normalize)

  /** The film of its card, its page's details added when it has a page. */
  def withDetail(card: Card, detailPage: Option[String], cinema: Cinema): CinemaMovie = {
    val detail   = detailPage.map(Jsoup.parse)
    val right    = detail.flatMap(doc => Option(doc.selectFirst("div.film-right")))
    val heading  = right.flatMap(titleOf)
    val year     = heading.flatMap(h => Heading.findFirstMatchIn(h).flatMap(m => Option(m.group(2)))).map(_.toInt)
    val fields   = right.map(labelled).getOrElse(Map.empty)
    val booked   = card.showtimes
    CinemaMovie(
      movie      = Movie(title = card.title, runtimeMinutes = fields.get("duration").flatMap(runtime), releaseYear = year, genres = fields.get("genre").toSeq.flatMap(ScraperParse.commaItems)),
      cinema     = cinema,
      posterUrl  = card.posterUrl,
      filmUrl    = card.detailUrl,
      synopsis   = right.flatMap(synopsis),
      cast       = fields.get("cast").toSeq.flatMap(ScraperParse.commaItems),
      director   = fields.get("director").toSeq.flatMap(ScraperParse.commaItems),
      showtimes  = booked,
      trailerUrl = detailPage.flatMap(Trailer.findFirstIn).orElse(card.trailer),
      ageRating  = right.flatMap(certificate).orElse(card.ageRating))
  }

  /** The film page's `<b>Label</b>  value` facts, label lower-cased. */
  private def labelled(right: Element): Map[String, String] =
    right.children.asScala.toSeq.filter(_.tagName == "b").flatMap { label =>
      label.nextSibling match {
        case text: TextNode => Some(label.text.trim.toLowerCase(java.util.Locale.ROOT) -> text.text.plain).filter(_._2.nonEmpty)
        case _              => None
      }
    }.reverse.toMap

  private def runtime(text: String): Option[Int] = {
    val total = Hours.findFirstMatchIn(text).map(_.group(1).toInt * 60).getOrElse(0) + Minutes.findFirstMatchIn(text).map(_.group(1).toInt).getOrElse(0)
    Some(total).filter(_ > 0)
  }

  /** The description: the text after the certificate's guidance line. */
  private def synopsis(right: Element): Option[String] =
    Option(right.selectFirst("span[class^=bbfc]")).flatMap(span => Iterator.iterate(span.nextSibling)(_.nextSibling).takeWhile(_ != null).collectFirst {
      case text: TextNode if text.text.plain.nonEmpty => text.text.plain
    })
}
