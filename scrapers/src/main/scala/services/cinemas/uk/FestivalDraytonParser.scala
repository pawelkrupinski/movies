package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of the Festival Drayton Centre's cinema pages (Market Drayton; a PHP site, captured 2026-12-07). The cinema page lists every
 * film in date order, each linking its own page (`cinemaFeature.php?EBENEZER-601`, [[filmLinks]]); a film's page is its title and
 * certificate in brackets ("EBENEZER  (12a)"), a trailer, a "Starring:" line, an approximate running time that INCLUDES the adverts (so it is
 * not the film's running time and is not carried), the poster, the synopsis, a "Book Now" link and an "Event Details" row for each
 * performance ("Monday 21st December   6pm"). The days print no year, so each is placed in the year its weekday falls in ([[UkPrintedDay]]).
 */
object FestivalDraytonParser {

  private val Billed = """^(.*?)\s*\(([A-Za-z0-9]+)\)$""".r
  private val Cast   = """(?s)Starring:\s*(.*?)(?:Approx\.|$)""".r

  /** The cinema page's film links as `cinemaFeature.php?<film>` paths, once each, in page order. */
  def filmLinks(html: String): Seq[String] =
    Jsoup.parse(html).select("a[href*=cinemaFeature.php?]").asScala.toSeq.map(_.attr("href")).map(href => href.substring(href.indexOf("cinemaFeature.php?"))).distinct

  /** One film page as the film it shows, none when no performance is left. */
  def film(html: String, pageUrl: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page      = Jsoup.parse(html, pageUrl)
    val booking   = Option(page.selectFirst("a.hvr-shutter-in-vertical")).map(_.attr("abs:href")).filter(_.nonEmpty)
    val showtimes = page.select("div.screen div.row").asScala.toSeq.flatMap(row => UkPrintedDay.spokenSlot(row.text.plain, today))
      .filter(at => ScrapeHorizon.includes(today)(at.toLocalDate)).distinct.sorted.map(Showtime(_, booking, None, Nil))
    val (title, certificate) = Option(page.selectFirst("div.title h3")).map(_.text.plain).getOrElse("") match {
      case Billed(title, certificate) => (title.nn.plain, AgeRating.normalize(certificate.nn)) // `.nn`: the pattern's groups bound here are mandatory
      case printed                    => (printed, None)
    }
    Option.when(title.nonEmpty && showtimes.nonEmpty)(CinemaMovie(
      movie      = Movie(title = title),
      cinema     = cinema,
      posterUrl  = Option(page.selectFirst("div.poster_wrap img.wide")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(pageUrl),
      synopsis   = Some(page.select("div.content_body > p").asScala.map(_.text.plain).filter(text => text.nonEmpty && text != "Book Now").mkString("\n\n")).filter(_.nonEmpty),
      cast       = Option(page.selectFirst("div.feature_copy")).flatMap(copy => Cast.findFirstMatchIn(copy.text.plain)).toSeq.flatMap(found => castOf(found.group(1).nn)), // `.nn`: the group is mandatory
      showtimes  = showtimes,
      trailerUrl = Option(page.selectFirst("div.video-container iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = certificate))
  }

  /** "Johnny Depp, Rupert Grint & Andrea Riseborough" as three names. */
  private def castOf(printed: String): Seq[String] = printed.split("""\s*(?:,|&|\band\b)\s*""").toSeq.map(_.plain).filter(_.nonEmpty)

}
