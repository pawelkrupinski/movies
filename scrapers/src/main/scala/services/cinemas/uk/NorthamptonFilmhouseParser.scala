package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScrapeImages, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of the Northampton Filmhouse's own site (`northamptonfilmhouse.com`, Royal & Derngate's cinema), captured 2026-12-06:
 *
 *  - the what's-on page: a card for each film (`#film-listing`), linking its page;
 *  - a film's page: the header's `year | certificate | N mins | genre / genre`, "Screening Dates" (a day with its time on every line,
 *    no year), a button to the film's ticket page, the film's own lines (`Director:`, `Starring:`, the synopsis paragraphs before the
 *    first rule and the venue's notes: a strand's name, its reviews), the YouTube trailer and each screening that has a ticket link of
 *    its own, in a bold line that names its kind ("Captioned: Wed 9 December 5:20pm").
 *
 * The site states no country or original title; its categories mix genres with the venue's strands (Silver Screen, Met Opera Live),
 * so only the genres of [[Genres]] are kept.
 */
object NorthamptonFilmhouseParser {

  private val Genres = Set("Action", "Adventure", "Animation", "Biography", "Comedy", "Crime", "Documentary", "Drama", "Family", "Fantasy", "History",
    "Horror", "Music", "Musical", "Mystery", "Romance", "Sci-Fi", "Thriller", "War", "Western")
  private val Runtime   = """(?i)(\d+)(?:\s*TBC)?\s*mins""".r
  private val Credit     = """(?i)^(directors?|starring)\s*:\s*(.+)$""".r
  private val CreditList = """\s*(?:,|&|\band\b)\s*""".r

  /** The film pages the what's-on page links, once each, in page order. */
  def filmUrls(whatsOn: String, base: String): Seq[String] =
    Jsoup.parse(whatsOn, base + "/").select("#film-listing a[href*=/films/]").asScala.map(_.attr("abs:href")).filter(_.nonEmpty).toSeq.distinct

  /** The film as the venue lists it from its page: None when no screening is on sale within the horizon of `today`. */
  def film(pageHtml: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page = Jsoup.parse(pageHtml, url)
    val own  = ticketLinks(page, today)
    val overview = Option(page.selectFirst("a.button[href*=/overview/]")).map(_.attr("abs:href"))
    val showtimes = screenings(page, today).map { start =>
      val link = own.get(start)
      Showtime(dateTime = start, bookingUrl = link.map(_.url).orElse(overview), format = if link.exists(_.captioned) then List("Subtitled") else Nil)
    }
    for
      title <- Option(page.selectFirst("h1.entry-title")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      if showtimes.nonEmpty
    yield {
      val lines   = Option(page.selectFirst("div.production-section__content div.content, section.production-section__content div.content")).toSeq.flatMap(_.children.asScala)
      val credits = lines.flatMap(line => Credit.findFirstMatchIn(line.text.collapsedSpaces)).map(m => m.group(1).nn.toLowerCase(Locale.ROOT) -> CreditList.split(m.group(2).nn).toSeq.map(_.trim).filter(_.nonEmpty)) // `.nn`: the groups read here are mandatory
      val facts   = Option(page.selectFirst("div.film-meta-inner"))
      CinemaMovie(
        movie     = Movie(title = title, releaseYear = facts.flatMap(year), genres = page.select("div.film-meta-inner span.film-cats a").asScala.map(_.text.trim).filter(Genres.contains).toSeq,
                          runtimeMinutes = facts.flatMap(meta => Runtime.findFirstMatchIn(meta.text)).map(_.group(1).nn.toInt).filter(_ > 0)), // `.nn`: the group is mandatory
        cinema    = cinema,
        posterUrl = ScrapeImages.printedOgImage(page),
        filmUrl   = Some(url),
        synopsis  = synopsis(lines),
        cast      = credits.collect { case ("starring", names) => names }.flatten,
        director  = credits.collect { case (kind, names) if kind.startsWith("director") => names }.flatten,
        showtimes = showtimes,
        trailerUrl = page.select("iframe[src]").asScala.map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer(_)).headOption,
        ageRating = Option(page.selectFirst("div.film-meta-inner span.film-cert")).map(_.text.trim).flatMap(AgeRating.normalize))
    }
  }

  /** The header's year: its first text, before the first bar. */
  private def year(meta: Element): Option[Int] = Option(meta.ownText.trim.takeWhile(_.isDigit)).filter(_.length == 4).map(_.toInt)

  /** The screenings the page lists as on sale: each line of "Screening Dates" a day and its time. */
  private def screenings(page: Document, today: LocalDate): Seq[LocalDateTime] =
    Option(page.selectFirst("p.showing-from span")).toSeq.flatMap(_.html.split("<br\\s*/?>").toSeq)
      .flatMap(line => UkPrintedDay.slot(Jsoup.parse(line).text.collapsedSpaces, today))
      .filter { case (day, _) => ScrapeHorizon.includes(today)(day) }.map { case (day, time) => day.atTime(time) }.distinct.sorted

  private case class TicketLink(url: String, captioned: Boolean)

  /** The screenings the film's text links to a ticket page of their own, by their start: a bold line of links, "Captioned: Wed 9 December 5:20pm". */
  private def ticketLinks(page: Document, today: LocalDate): Map[LocalDateTime, TicketLink] =
    page.select("div.content p > strong").asScala.toSeq.flatMap { line =>
      val captioned = line.ownText.trim.toLowerCase(Locale.ROOT).startsWith("captioned")
      line.select("a[href]").asScala.toSeq.flatMap { link =>
        UkPrintedDay.slot(link.text.collapsedSpaces, today).map { case (day, time) => day.atTime(time) -> TicketLink(link.attr("abs:href"), captioned) }
      }
    }.toMap

  /** The film's own words: the plain paragraphs up to the first rule, less the credit lines, a bold line (the venue's note of a strand or a screening) and the reviews. */
  private def synopsis(lines: Seq[Element]): Option[String] = {
    val paragraphs = lines.takeWhile(_.tagName != "hr").filter(_.tagName == "p").filterNot(isNote)
    Some(paragraphs.map(_.text.collapsedSpaces).filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty)
  }

  private def isNote(paragraph: Element): Boolean = {
    val text = paragraph.text.collapsedSpaces
    text.isEmpty || Credit.findFirstIn(text).isDefined || Option(paragraph.selectFirst("strong")).exists(_.text.collapsedSpaces == text)
  }
}
