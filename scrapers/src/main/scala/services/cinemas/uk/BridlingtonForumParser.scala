package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of the Forum Bridlington's cinema (`www.bridforum.com`, a Webflow site, selling through Internet Ticketing's
 * `eu.internet-ticketing.com/sales/FORBRI`), captured 2026-12-05. The Forum is also a bowling alley and a bounce park, which sell
 * through the same box office, so the box office page alone cannot say what is a film. Three pages answer:
 *
 *  - the site's `/cinema` page, a card a film now showing or coming soon (`div.moviecardcinema`, `div.moviecardcinemacoming`):
 *    "Hexed (PG)" with its poster as a background image, a YouTube trailer link (a Bing search link is no trailer), the film's own
 *    page and the box office's `start?film=<id>` link, the id the box office files the film's screenings under;
 *  - the box office's `start` page, a block a title (`div.start-performance-box`, the films and the activities alike) with a date
 *    row ("Saturday 5th December") of time buttons each linking `book?perfcode=<n>`: every day on sale, one request;
 *  - the film's page on the site (`/movies/<slug>`): directors, cast and synopsis.
 *
 * The box office page states no runtime, genre or certificate; the site states the certificate in the card's title.
 */
object BridlingtonForumParser {

  /** A card of the cinema page: the film, and where its screenings and page are. */
  final case class Card(title: String, certificate: Option[String], posterUrl: Option[String], trailerUrl: Option[String], pageUrl: Option[String], ticketFilm: Option[String])

  /** What the film's own page adds to its card. */
  final case class Page(director: Seq[String], cast: Seq[String], synopsis: Option[String], posterUrl: Option[String], trailerUrl: Option[String])

  private val Named      = """(?i)^(.*?)\s*\(([^)]+)\)\s*(?:BOOK NOW!)?\s*$""".r
  private val Background = """url\(["']?([^"')]+)""".r
  private val TicketFilm = """start\?film=(\d+)""".r
  private val Launch     = """btn-launch-(\d+)""".r

  /** The cinema page's films, a card each, in page order. */
  def cards(html: String, base: String): Seq[Card] = {
    val page = Jsoup.parse(html, base)
    val found = page.select("div.moviecardcinema, div.moviecardcinemacoming").asScala.toSeq.flatMap { card =>
      Option(card.selectFirst("div.moviename")).map(_.text.collapsedSpaces).filter(_.nonEmpty).map { name =>
        val (title, certificate) = name match {
          case Named(title, certificate) => (title.nn.trim, AgeRating.normalize(certificate.nn)) // `.nn`: the pattern's groups bound here are mandatory
          case other                     => (other.replaceFirst("(?i)\\s*BOOK NOW!$", "").trim, None)
        }
        Card(
          title       = title,
          certificate = certificate,
          posterUrl   = Option(card.selectFirst("[style*=background-image]")).flatMap(el => Background.findFirstMatchIn(el.attr("style"))).map(_.group(1).nn.trim).filter(_.nonEmpty), // `.nn`: the group is mandatory
          trailerUrl  = Option(card.selectFirst("a.playimgwrapcinema[href^=https://www.youtube.com/watch]")).map(_.attr("href").trim),
          pageUrl     = Option(card.selectFirst("a.eyeimgwrapcinema[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
          ticketFilm  = Option(card.selectFirst("a.moviescms[href]")).flatMap(link => TicketFilm.findFirstMatchIn(link.attr("href"))).map(_.group(1).nn)) // `.nn`: the group is mandatory
      }
    }
    require(found.nonEmpty, s"no film card on the Forum's cinema page $base — the site changed")
    found
  }

  /** A film's own page. */
  def filmPage(html: String, base: String): Page = {
    val page = Jsoup.parse(html, base)
    Page(
      director  = credits(page, "div.directorsname"),
      cast      = credits(page, "div.castnames"),
      synopsis  = Option(page.selectFirst("div.synopsis")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      posterUrl = Option(page.selectFirst("div.moviedetailposterwrap img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      trailerUrl = page.select("a[href^=https://www.youtube.com/watch]").asScala.headOption.map(_.attr("href").trim))
  }

  /** A credits line ("A, B", "A · B"); the venue's "TBC" is no name. */
  private def credits(page: org.jsoup.nodes.Document, selector: String): Seq[String] =
    Option(page.selectFirst(selector)).toSeq.flatMap(el => el.text.split("[,|·]").toSeq.map(_.trim)).filter(name => name.nonEmpty && !name.equalsIgnoreCase("TBC"))

  /** The box office's screenings by film id, within the horizon of `today`, each linking `bookUrl` + its `book?perfcode=<n>`. */
  def screenings(html: String, bookUrl: String, today: LocalDate): Map[String, Seq[Showtime]] = {
    val page = Jsoup.parse(html)
    page.select("div.start-performance-box").asScala.toSeq.flatMap { box =>
      for
        id <- box.select("a.showtime-button").asScala.headOption.flatMap(button => Launch.findFirstMatchIn(button.className)).map(_.group(1).nn) // `.nn`: the group is mandatory
      yield id -> (for
        label  <- box.select("div.col-md-4.row").asScala.toSeq
        day    <- AdmitOneScheduleParser.dayOf(label.text, today).toSeq if ScrapeHorizon.includes(today)(day)
        buttons = Option(label.nextElementSibling).toSeq.flatMap(_.select("a.showtime-button[data-href]").asScala)
        button <- buttons
        time   <- ScrapeClock.parseHHmm(button.text).toSeq
      yield Showtime(dateTime = day.atTime(time), bookingUrl = Some(bookUrl + button.attr("data-href").stripPrefix("book"))))
    }.toMap
  }

  /** A film of the cinema page with screenings on sale at the box office. */
  final case class Listed(card: Card, shown: Seq[Showtime])

  /** The cards the box office holds screenings for, each once, in page order: a film with no ticket link or nothing on sale is no listing. */
  def listed(cards: Seq[Card], screened: Map[String, Seq[Showtime]]): Seq[Listed] =
    cards.distinctBy(_.ticketFilm).flatMap(card => card.ticketFilm.flatMap(screened.get).filter(_.nonEmpty).map(Listed(card, _)))

  /** The films as the Forum lists them: each card's facts, its page's (`pages`, the page's HTML in `entries`' order, none for a card with no page link) and its screenings. */
  def films(entries: Seq[Listed], pages: Seq[Option[String]], cinema: Cinema): Seq[CinemaMovie] =
    entries.zip(pages).map { (listed, html) =>
      val page = (for  url <- listed.card.pageUrl; body <- html  yield filmPage(body, url)).getOrElse(NoPage)
      CinemaMovie(
        movie      = Movie(title = listed.card.title),
        cinema     = cinema,
        posterUrl  = listed.card.posterUrl.orElse(page.posterUrl),
        filmUrl    = listed.card.pageUrl,
        synopsis   = page.synopsis,
        cast       = page.cast,
        director   = page.director,
        showtimes  = listed.shown.sortBy(_.dateTime),
        trailerUrl = listed.card.trailerUrl.orElse(page.trailerUrl),
        ageRating  = listed.card.certificate)
    }

  private val NoPage = Page(Nil, Nil, None, None, None)
}
