package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element, TextNode}
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the Depot, Lewes (`lewesdepot.org`: its own WordPress theme over Jacro-style ticketing), captured 2026-12-05.
 * The programme is a page a film (events too: a wine tasting, a workshop), `/film/<slug>`, which lists every screening and
 * every fact the venue holds, and four listings that link them:
 *
 *  - `/` (the films on the home page), `/whats-on/calendar` (a `div.film-calendar-film[data-link]` for each film in each day
 *    of the calendar), `/whats-on/coming-up` and `/whats-on/event-cinema`;
 *  - the film page: "Dir: A, B / Cast: C, D / 115mins 2026 UK | US Certificate: 12A English" in one block (a part missing when
 *    the venue holds none; a Depot event says "Depot event" instead and is no film), the synopsis, the trailer, the image, access
 *    markers ("Subtitled", "Audio Described") and a `div.performance-batch` a day of `a.film-time` buttons with the screen in
 *    their title and the booking link in the popup beside them.
 *
 * The year is the film's production year (2009 for Jennifer's Body). No original title or genre is stated.
 */
object LewesDepotParser {

  private val FilmPath = """^/film/[^/?#]+$""".r
  private val Year     = """(\d{4})""".r
  private val NonBreakingSpace = "\u00a0"
  private val Markers  = Map("Subtitled" -> "Subtitled", "Audio Described" -> "AD")

  /** The film pages a listing page links, once each, as absolute URLs. */
  def filmUrls(html: String, base: String): Seq[String] = {
    val page = Jsoup.parse(html, base)
    val links = page.select("a[href], [data-link]").asScala.toSeq.flatMap { element =>
      Seq(element.attr("abs:href"), if (element.hasAttr("data-link")) base.stripSuffix("/") + element.attr("data-link") else "").filter(_.nonEmpty)
    }
    links.filter(url => FilmPath.matches(java.net.URI.create(url).getPath) && url.startsWith(base)).map(_.takeWhile(c => c != '?' && c != '#')).distinct
  }

  /** The film as the venue lists it, from its own page: every screening within the horizon of `today`. None for a Depot event
   *  (not a film) and for a page with no screening within the horizon. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page  = Jsoup.parse(html, url)
    for {
      title <- Option(page.selectFirst("div.film-details-single h2")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      block <- Option(page.selectFirst("div.film-details-column h1.visible-sm")).flatMap(h1 => Option(h1.parent))
      line   = lineOf(block) if !line.fragments.contains("Depot event")
      shown  = showtimes(page, today, line.formats) if shown.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = line.runtime, releaseYear = line.year, countries = line.countries),
      cinema    = cinema,
      posterUrl = Option(page.selectFirst("div.btn-vid img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Some(url),
      synopsis  = Option(page.selectFirst("div.film-details-single p")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      cast      = credit(block, "Cast:"),
      director  = credit(block, "Dir:"),
      showtimes = shown,
      trailerUrl = Option(page.selectFirst("iframe#trailer[src]")).map(_.attr("src").trim).filter(_.nonEmpty),
      ageRating = line.certificate.flatMap(AgeRating.normalize))
  }

  /** What the block's last line states, in the order the venue prints it: running time, production year, countries ("UK | US"),
   *  "Certificate: 12A" and the language, split by the non-breaking spaces between them. */
  private final case class Line(fragments: Seq[String], runtime: Option[Int], year: Option[Int], countries: Seq[String], certificate: Option[String], formats: List[String])

  private def lineOf(block: Element): Line = {
    val line      = block.textNodes.asScala.map(_.getWholeText).find(_.matches("(?s).*\\d+\\s*mins?.*")).getOrElse("")   // the credits and access markers are text nodes of their own
    val fragments = line.split(NonBreakingSpace).map(_.collapsedSpaces).filter(_.nonEmpty).toSeq
    val rest      = fragments.dropWhile(!_.matches("(?i)\\d+\\s*mins?"))
    val afterRuntime = rest.drop(1)
    val year      = afterRuntime.headOption.filter(Year.matches).map(_.toInt)
    val afterYear = if (year.isDefined) afterRuntime.drop(1) else afterRuntime
    Line(
      fragments   = fragments,
      runtime     = rest.headOption.flatMap(ScraperParse.minutesIn),
      year        = year,
      countries   = afterYear.headOption.filterNot(_.startsWith("Certificate:")).toSeq.flatMap(_.split("\\|").map(_.trim).filter(_.nonEmpty)),
      certificate = afterYear.find(_.startsWith("Certificate:")).map(_.stripPrefix("Certificate:").trim),
      formats     = Markers.collect { case (marker, token) if block.text.contains(marker) => token }.toList.sorted)
  }

  /** A credit of the block ("Dir: A, B"): the text after its label up to the next line. */
  private def credit(block: Element, label: String): Seq[String] =
    block.select("strong").asScala.find(_.text.trim == label).flatMap(strong => Option(strong.nextSibling)).collect { case text: TextNode => text.getWholeText }
      .toSeq.flatMap(ScraperParse.commaItems)

  private def showtimes(page: Document, today: LocalDate, formats: List[String]): Seq[Showtime] =
    for {
      batch  <- page.select("div.performance-batch").asScala.toSeq
      day    <- Option(batch.selectFirst("div.show_date p")).flatMap(label => AdmitOneScheduleParser.dayOf(label.text, today)).toSeq if ScrapeHorizon.includes(today)(day)
      slot   <- batch.select("div.date_time").asScala.toSeq
      button <- Option(slot.selectFirst("a.film-time")).toSeq
      time   <- ScrapeClock.meridiemClockIn(button.text).toSeq
    } yield Showtime(
      dateTime   = day.atTime(time),
      bookingUrl = Option(slot.selectFirst("a[href*=booknow]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      room       = Option(button.attr("title")).map(_.trim).filter(_.nonEmpty),
      format     = formats)
}
