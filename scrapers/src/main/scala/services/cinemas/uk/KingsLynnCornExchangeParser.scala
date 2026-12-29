package services.cinemas.uk

import java.net.URI
import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, TextNode}
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of the King's Lynn Corn Exchange's cinema programme (captured 2026-12-07):
 *
 *  - the what's-on list is the form POST the page's "Load more" makes (`offset` the page, `department=Cinema`, `size=21`): cards, each
 *    linking `/cinema/whats-on/event/<slug>/`, and a `theEnd` marker after the last card of the last page;
 *  - an event's page has its title, the free text (the synopsis, "Cert 12A", "Running time ..."; an event-cinema night's cast and crew
 *    as free text), the YouTube trailer's iframe when it has one, the poster in the gallery, the screen under "Venue", and a table of
 *    its screenings: the day as printed ("Monday 7 December", no year), the time ("4:30pm") and the Patron Tools booking link.
 *
 * "Running time approx 2hrs + ads" is the slot with the adverts, so only a running time that does not say "ads" is read. The page offers
 * no director, year, country or genre.
 */
object KingsLynnCornExchangeParser {

  /** The form body that asks for page `offset` of the cinema list. */
  def listRequest(offset: Int): String = s"offset=$offset&department=Cinema&venue=&dateRange=&size=21&groupInMonth=true"

  /** The event pages a list page links, each once, as the paths the site serves them under. */
  def eventPaths(listHtml: String): Seq[String] =
    Jsoup.parseBodyFragment(listHtml).select("article.c-card a.c-card__image-wrap[href]").asScala.map(_.attr("href")).toSeq.distinct.map(encoded)

  /** Whether a list page is the last: it carries the end marker, or no event at all. */
  def endsList(listHtml: String): Boolean = listHtml.contains("theEnd") || eventPaths(listHtml).isEmpty

  /** The film an event page describes with its screenings within the horizon of `today`; none when none is on sale. */
  def event(html: String, url: String, origin: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc       = Jsoup.parse(html)
    val title     = doc.select("h1.c-headline").asScala.headOption.map(_.text.plain).filter(_.nonEmpty)
      .getOrElse(throw new IllegalArgumentException(s"$url has no title — the site changed"))
    val paragraphs = lines(doc)
    val room      = doc.select(".o-pod").asScala.find(_.select(".o-pod__title").text.plain == "Venue").map(_.select(".o-pod__info").text.plain).filter(_.nonEmpty)
    val showtimes = doc.select("table tr").asScala.flatMap(row => screening(row, room, today)).filter(at => ScrapeHorizon.includes(today)(at.dateTime.toLocalDate)).toSeq.sortBy(_.dateTime)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie      = UkText.movieTitled(title).copy(runtimeMinutes = paragraphs.collectFirst { case Running(time) => time.nn }.flatMap(runtime)), // `.nn`: the bound group is mandatory
      cinema     = cinema,
      posterUrl  = poster(doc, origin),
      filmUrl    = Some(url),
      synopsis   = paragraphs.find(text => text.length >= MinSynopsis && !Metadata.matches(text)),
      showtimes  = showtimes,
      trailerUrl = doc.select(".s-free-content iframe[src]").asScala.map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer(_)).headOption,
      ageRating  = paragraphs.collectFirst { case Certificate(rating) => rating.nn }.flatMap(AgeRating.normalize))) // `.nn`: the bound group is mandatory
  }

  private val MinSynopsis  = 40
  private val Certificate  = """(?i)^Cert\.?\s+(\S+)$""".r
  private val Running      = """(?i)^Running time\s+(.+)$""".r
  private val Metadata     = """(?i)^(Cert\.?\s|Running time|Cast:|Creatives:).*""".r

  /** A running time that is the film's own: the page's "approx 2hrs + ads" is the slot, not the film. */
  private def runtime(printed: String): Option[Int] = Option.when(!printed.toLowerCase(java.util.Locale.ROOT).contains("ads"))(printed.hoursAndMinutes).flatten

  /** The free text's lines: a paragraph, or a line of one that a `<br>` breaks ("Cert PG" over "Running time 1hr 43min"). */
  private def lines(doc: Document): Seq[String] =
    doc.select(".s-free-content p").asScala.toSeq.flatMap { paragraph =>
      paragraph.select("br").forEach(_.replaceWith(new TextNode("\n")))
      paragraph.wholeText.split("\n").toSeq
    }.map(_.plain).filter(_.nonEmpty)

  private def screening(row: org.jsoup.nodes.Element, room: Option[String], today: LocalDate): Option[Showtime] = {
    val cells = row.select("td").asScala.map(_.text.plain)
    for
      day  <- cells.headOption
      time <- cells.lift(1)
      at   <- UkPrintedDay.spokenSlot(s"$day $time", today)
    yield Showtime(at, Some(row.select("a[href]").attr("href")).filter(_.nonEmpty), room, Nil)
  }

  private def poster(doc: Document, origin: String): Option[String] =
    Some(doc.select("a.c-gallery__item[href]").attr("href")).filter(_.nonEmpty).orElse(Some(doc.select("meta[property=og:image]").attr("content")).filter(_.nonEmpty))
      .map(src => if src.startsWith("http") then src else origin + src)

  /** A path as a request line carries it: the characters beyond ASCII (an Italian accent in a title's slug) percent-encoded. */
  private def encoded(path: String): String = new URI(null, null, path, null).toASCIIString
}
