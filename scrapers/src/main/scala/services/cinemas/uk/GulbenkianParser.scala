package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure reader of the Gulbenkian's own site (`thegulbenkian.co.uk`, Canterbury), captured 2026-12-06:
 *
 *  - the theme's what's-on fragment: an `item-wrapper` for every event the venue sells, labelled (`div.labels`: Film, Live events,
 *    Festival ...), with its title, its page, its `Age certificate:` and `Duration:` lines and, for a film, a `time[datetime]` and
 *    ticket link for every screening;
 *  - a film's page: the summary (`h1.summary`) and paragraphs of the whole synopsis, a trailer's YouTube embed, `Director:` in the
 *    film details and the poster as `og:image`.
 *
 * The site states no year, cast, genres or country. A broadcast (RBO Live) is labelled Film and states no certificate.
 */
object GulbenkianParser {

  /** A film of the what's-on fragment, as the card states it. */
  case class Listed(title: String, page: String, certificate: Option[String], runtimeMinutes: Option[Int], showtimes: Seq[Showtime])

  private val FamilyFilmPrefix = """(?i)^family film:\s*""".r
  private val Certificate      = """(?i)Age certificate:\s*(\S+)""".r
  private val Duration         = """(?i)Duration:\s*(\d+)\s*mins?""".r
  private val CaptionedNote    = """(?i)^there will be an? .*(captioned|relaxed|audio[- ]described|BSL).*""".r

  /** The films of the fragment with a screening from `today` on, in page order; an event not labelled Film is no film. */
  def listed(fragment: String, today: LocalDate): Seq[Listed] =
    Jsoup.parse(fragment).select("div.item-wrapper").asScala.toSeq.filter(isFilm).flatMap(listing(_, today))

  private def isFilm(item: Element): Boolean = Option(item.selectFirst("div.labels")).exists(_.text.trim == "Film")

  private def listing(item: Element, today: LocalDate): Option[Listed] = {
    val showtimes = item.select("ul.event-card-performance-list li").asScala.toSeq.flatMap { performance =>
      Option(performance.selectFirst("time[datetime]")).flatMap(time => TimeValue.of(LocalDateTime.parse(time.attr("datetime").replace(' ', 'T'))))
        .filter(start => ScrapeHorizon.includes(today)(start.toLocalDate))
        .map(start => Showtime(dateTime = start, bookingUrl = Option(performance.selectFirst("a[href]")).map(_.attr("href")).filter(_.nonEmpty)))
    }
    val facts = item.select("p.secondary-information").asScala.map(_.text.collapsedSpaces).toSeq
    for {
      title <- Option(item.selectFirst("h4")).map(_.text.collapsedSpaces).map(FamilyFilmPrefix.replaceFirstIn(_, "")).filter(_.nonEmpty)
      page  <- Option(item.selectFirst("a[href*=/events/]")).map(_.attr("href")).filter(_.nonEmpty)
      if showtimes.nonEmpty
    } yield Listed(
      title          = title,
      page           = page,
      certificate    = facts.collectFirst { case Certificate(rating) => rating }.flatMap(AgeRating.normalize),
      runtimeMinutes = facts.collectFirst { case Duration(minutes) => minutes.toInt }.filter(_ > 0),
      showtimes      = showtimes)
  }

  /** The film with its page's facts: the whole synopsis, the director, the trailer and the poster. */
  def film(listed: Listed, pageHtml: String, cinema: Cinema): CinemaMovie = {
    val page = Jsoup.parse(pageHtml, listed.page)
    CinemaMovie(
      movie      = Movie(title = listed.title, runtimeMinutes = listed.runtimeMinutes),
      cinema     = cinema,
      posterUrl  = Option(page.selectFirst("meta[property=og:image]")).map(_.attr("content")).filter(_.nonEmpty),
      filmUrl    = Some(listed.page),
      synopsis   = synopsis(page),
      director   = Option(page.selectFirst("div.sidebar-element-film-details div:matchesOwn(^Director:)")).toSeq
        .flatMap(line => ScraperParse.listItems(line.text.stripPrefix("Director:"))),
      showtimes  = listed.showtimes,
      trailerUrl = page.select("div.entry-content iframe[src]").asScala.map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer(_)).headOption,
      ageRating  = listed.certificate)
  }

  /** The page's summary, then its paragraphs up to the trailer, less the venue's note of a captioned screening and a summary the first paragraph already opens with (its sentence, less the full stop). */
  private def synopsis(page: Document): Option[String] = {
    val summary    = Option(page.selectFirst("div.entry-content h1.summary")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
    val paragraphs = page.select("div.entry-content > p").asScala.toSeq.takeWhile(element => Option(element.selectFirst("iframe")).isEmpty)
      .map(_.text.collapsedSpaces).filter(text => text.nonEmpty && CaptionedNote.findFirstIn(text).isEmpty)
    val lines = summary.filterNot(opening => paragraphs.headOption.exists(_.startsWith(opening.stripSuffix(".")))).toSeq ++ paragraphs
    Some(lines.mkString("\n")).filter(_.nonEmpty)
  }
}
