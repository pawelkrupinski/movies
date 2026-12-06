package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeHorizon}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of the Whitby Pavilion's own site (`whitbypavilion.co.uk`), captured 2026-12-06:
 *
 *  - the cinema archive (`/event-type/cinema/`): an `article.event-card` for each film, its title with the certificate in brackets
 *    ("Ebenezer (12a)"; some films have none), its event page and a booking modal whose rows are a day with its time ("Sun 13 December
 *    2026 - 2:00pm") and the Ticketmaster page of that screening. The archive pages by [[PostsPerPage]];
 *  - a film's event page: its synopsis (the paragraphs beside the booking box) and the poster as `og:image`.
 *
 * The site states no running time, director, cast, genres, trailer or year.
 */
object WhitbyPavilionParser {

  /** A film of the archive, as its card states it. */
  case class Listed(title: String, page: String, certificate: Option[String], showtimes: Seq[Showtime])

  /** The archive shows this many films a page: a full page may have a next one this reader does not follow, so it refuses it. */
  val PostsPerPage = 9

  private val TitleWithCertificate = """(?i)^(.+?)\s*\(\s*(U|PG|12A?|15|18|R18)\s*\)$""".r

  /** The films of the archive with a screening from `today` on, in page order. */
  def listed(archive: String, today: LocalDate): Seq[Listed] = {
    val cards = Jsoup.parse(archive).select("article.event-card").asScala.toSeq
    require(cards.size < PostsPerPage, s"the Whitby Pavilion's cinema archive shows a full page of $PostsPerPage films — it pages, and this reader reads one page")
    cards.flatMap(card => listing(card, showtimes(card, today)))
  }

  /** The screenings of a card's modal, one table row each, from `today` on within the horizon. */
  private def showtimes(card: Element, today: LocalDate): Seq[Showtime] =
    card.select("div.modal tbody tr").asScala.toSeq.flatMap { row =>
      UkPrintedDay.slot(row.selectFirst("p").text.collapsedSpaces, today).filter { case (day, _) => ScrapeHorizon.includes(today)(day) }
        .map { case (day, time) => Showtime(dateTime = day.atTime(time), bookingUrl = Option(row.selectFirst("a[href]")).map(_.attr("href")).filter(_.nonEmpty)) }
    }

  /** The card's film when it has a title and a screening on sale. */
  private def listing(card: Element, showtimes: Seq[Showtime]): Option[Listed] =
    for {
      link <- card.select("h2 a[href]").asScala.find(_.text.trim.nonEmpty) // the card's own wrapping link, split off by the parser, is empty
      raw   = link.text.collapsedSpaces if showtimes.nonEmpty && raw.nonEmpty
    } yield TitleWithCertificate.findFirstMatchIn(raw) match {
      case Some(m) => Listed(m.group(1), link.attr("href"), AgeRating.normalize(m.group(2)), showtimes)
      case None    => Listed(raw, link.attr("href"), None, showtimes)
    }

  /** The film with its page's synopsis and poster. */
  def film(listed: Listed, pageHtml: String, cinema: Cinema): CinemaMovie = {
    val page = Jsoup.parse(pageHtml, listed.page)
    CinemaMovie(
      movie     = Movie(title = listed.title),
      cinema    = cinema,
      posterUrl = Option(page.selectFirst("meta[property=og:image]")).map(_.attr("content")).filter(_.nonEmpty),
      filmUrl   = Some(listed.page),
      synopsis  = Some(page.select("p.wp-block-paragraph").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty),
      showtimes = listed.showtimes,
      ageRating = listed.certificate)
  }
}
