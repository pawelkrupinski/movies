package services.cinemas.pl

import java.time.{LocalDate, LocalTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.{ListingLedger, ListingPages, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse}
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

/**
 * Kino Parczew. `kinoparczew.pl` (WordPress/Elementor) lists its current
 * films as a homepage grid of `a[href*=/filmy/]` cards; each film's OWN page
 * (`/filmy/<slug>/`) carries both its identity and its full schedule — there
 * is no separate showtimes listing to merge against. The detail page's
 * `<table>` has one `<tr>` per field (`td.table-cell-head` label,
 * `td.table-cell-entry` value):
 *   - `W kinie:`         one or more "Codziennie od DD.MM.YYYY do DD.MM.YYYY
 *                        o godzinie HH:MM[ i HH:MM]" lines, `<br>`-separated
 *   - `Format:`          `<li>` list, e.g. "2D"
 *   - `Długość:`         runtime in minutes
 *   - `Gatunek:`         `<li>` list of genres
 *   - `Reżyseria:`       plain-text director(s), comma-separated; ".." when unknown
 *   - `Kraj produkcji:`  `<li>` list of countries
 * No online ticketing — reservation is phone-only, so `bookingUrl` stays
 * `None`. Each "Codziennie od X do Y o godzinie …" run expands to one
 * showtime per day at its listed time(s) ([[ScrapeDates.dailyRange]]).
 * Titles are shouted (`LALKA`) and run through [[ScraperParse.sentenceCase]].
 */
class KinoParczewClient(http: HttpFetch, override val cinema: Cinema = KinoParczew)
    extends SingleSiteScraper {

  protected def siteUrl: String = KinoParczewClient.HomeUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val filmUrls = KinoParczewClient.filmLinks(HttpRead.page(http, KinoParczewClient.HomeUrl))
    val byUrl = ListingPages.readMore("kino-parczew", filmUrls, identity[String]) { url =>
      Option(HttpRead.page(http, url)).flatMap(KinoParczewClient.parseFilm(_, url, cinema))
    }.toMap
    filmUrls.flatMap(byUrl.get).flatten.sortBy(_.movie.title)
  }
}

object KinoParczewClient {

  val HomeUrl = "https://kinoparczew.pl"

  private val FilmLink = """^https://kinoparczew\.pl/filmy/[^/]+/?$""".r

  // "Codziennie od 02.10.2026 do 08.10.2026 o godzinie 16:00 i 19:00"
  private val Run =
    rx"""(?i)codziennie\s+od\s+(\d{1,2})\.(\d{1,2})\.(\d{4})\s+do\s+(\d{1,2})\.(\d{1,2})\.(\d{4})\s+o\s+godzinie\s+${ScrapeClock.ClockParts}(?:\s+i\s+${ScrapeClock.ClockParts})?"""

  def filmLinks(homeHtml: String): Seq[String] =
    Jsoup.parse(homeHtml, HomeUrl).select("a[href*=/filmy/]").asScala.toSeq
      .map(_.attr("abs:href"))
      .filter(FilmLink.findFirstIn(_).isDefined)
      .distinct

  def parseFilm(html: String, url: String, cinema: Cinema): Option[CinemaMovie] = {
    val document = Jsoup.parse(html, url)
    Option(document.selectFirst("h1.entry-title")).map(_.text.trim).filter(_.nonEmpty).map { rawTitle =>
      val fields = fieldsOf(document)
      val format = fields.get("format").map(liTextsOf).getOrElse(Seq.empty)
      val showtimes = fields.get("w kinie").toSeq.flatMap(runsIn).flatMap { case (from, to, times) =>
        times.flatMap(t => ScrapeDates.dailyRange(from, to, t))
      }.distinct.sorted.map(dt => Showtime(dt, None, format = format.toList))

      CinemaMovie(
        movie     = Movie(
          title          = ScraperParse.sentenceCase(rawTitle),
          runtimeMinutes = fields.get("długość").flatMap(e => """\d+""".r.findFirstIn(e.text)).flatMap(n => n.toIntOption),
          countries      = fields.get("kraj produkcji").map(liTextsOf).getOrElse(Seq.empty),
          genres         = fields.get("gatunek").map(liTextsOf).getOrElse(Seq.empty)
        ),
        cinema    = cinema,
        posterUrl = Option(document.selectFirst("img[itemprop=image]")).flatMap(ScrapeImages.largestImageUrl),
        filmUrl   = Some(url),
        synopsis  = synopsisOf(document),
        // A name has a letter in it: the site fills an unknown director with a ".." placeholder.
        director  = fields.get("reżyseria").map(_.text.split(",").toSeq.map(_.trim).filter(_.exists(_.isLetter)))
                      .getOrElse(Seq.empty),
        showtimes = showtimes
      )
    }
  }

  private def fieldsOf(document: Document): Map[String, Element] =
    document.select("table tr").asScala.toSeq.flatMap { tr =>
      for
        head  <- Option(tr.selectFirst("td.table-cell-head"))
        entry <- Option(tr.selectFirst("td.table-cell-entry"))
      yield head.text.trim.stripSuffix(":").toLowerCase(Locale.ROOT) -> entry
    }.toMap

  private def liTextsOf(entry: Element): Seq[String] =
    entry.select("li").asScala.toSeq.map(_.text.trim).filter(_.nonEmpty)

  private def runsIn(entry: Element): Seq[(LocalDate, LocalDate, Seq[LocalTime])] =
    ScraperParse.linesOf(entry).flatMap(l => Run.findFirstMatchIn(l)).flatMap { m =>
      for
        from <- ScrapeDates.date(m.group(3).nn.toInt, m.group(2).nn.toInt, m.group(1).nn.toInt) // `.nn`: the groups read here are mandatory
        to   <- ScrapeDates.date(m.group(6).nn.toInt, m.group(5).nn.toInt, m.group(4).nn.toInt) // `.nn`: the groups read here are mandatory
      yield {
        val times = Seq(
          ScrapeClock.clockAt(m, 7),
          ScrapeClock.clockAt(m, 9)
        ).flatten
        (from, to, times)
      }
    }

  private def synopsisOf(document: Document): Option[String] =
    document.select("div.movie-content h2").asScala.toSeq
      .find(_.text.trim.equalsIgnoreCase("Opis filmu"))
      .flatMap(h => Option(h.nextElementSibling))
      .filter(_.tagName == "p")
      .map(_.text.trim)
      .filter(_.nonEmpty)
}
