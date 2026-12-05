package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a venue on the newer Admit One site template (`<venue>.admit-one.eu`, Brunswick Moviebowl Londonderry,
 * captured 2026-12-05). Its home page lists the films as panels with no times (they load by AJAX, a day at a time), but each
 * panel's poster is `filmimages/small/<code>.jpg`, and `<code>` is the film's `details/?eventCode=<code>` page, which holds
 * everything: the title, the certificate badge, `Directed by`, `Release Date`, `Genre`, `Run Time` (minutes), `Rating Advice`,
 * the `Synopsis`, and a `SHOWTIMES` list of EVERY day the film has, each time a link to its booking page. No cast and no trailer.
 *
 * `Release Date` is the booking's own (Home Alone 2 says 21/12/2024, a 1992 film re-released), so it is the film's year's upper
 * bound, never its year.
 */
object AdmitOneDetailsParser {

  private val PosterCode = """filmimages/small/(\d+)\.jpg""".r
  private val Year       = """(\d{4})\s*$""".r

  /** The film codes of the home page's panels, once each, in page order. */
  def filmCodes(home: String): Seq[String] =
    PosterCode.findAllMatchIn(home).map(_.group(1)).toSeq.distinct

  /** The film's page → the film with every screening from `today` on; none when it has no screening left. */
  def film(html: String, pageUrl: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page  = Jsoup.parse(html, pageUrl)
    val facts = page.select("p:has(> b)").asScala.flatMap(fact).toMap
    val showtimes = for {
      heading <- page.select("h3").asScala.toSeq
      day     <- UkPrintedDay.Pattern.findFirstMatchIn(heading.text).flatMap(UkPrintedDay.date(_, today)).toSeq if ScrapeHorizon.includes(today)(day)
      link    <- Option(heading.nextElementSibling).toSeq.flatMap(_.select("a[href]").asScala)
      time    <- ScrapeClock.meridiemClockIn(link.text).toSeq
    } yield Showtime(dateTime = LocalDateTime.of(day, time), bookingUrl = Some(link.attr("abs:href")).filter(_.nonEmpty))
    for {
      title <- Option(page.selectFirst("h1.text-black")).map(_.text.collapsedSpaces).filter(_.nonEmpty) if showtimes.nonEmpty
    } yield CinemaMovie(
      movie = Movie(
        title                = title,
        runtimeMinutes       = facts.get("Run Time").flatMap(_.takeWhile(_.isDigit).toIntOption).filter(_ > 0),
        genres               = facts.get("Genre").toSeq.flatMap(ScraperParse.listItems),
        releaseYearUpperBound = facts.get("Release Date").flatMap(Year.findFirstMatchIn(_)).map(_.group(1).toInt)),
      cinema    = cinema,
      posterUrl = Option(page.selectFirst("img[src*=filmimages]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Some(pageUrl),
      synopsis  = facts.get("Synopsis").filter(_.nonEmpty),
      director  = facts.get("Directed by").toSeq.flatMap(ScraperParse.creditItems),
      showtimes = showtimes.sortBy(_.dateTime),
      externalIds = "[?&]eventCode=(\\d+)".r.findFirstMatchIn(pageUrl).map(m => "admitone" -> m.group(1)).toMap,
      ageRating = Option(page.selectFirst("img.OLCT_eventLargeRating")).map(_.attr("alt").stripPrefix("Rating").trim).flatMap(AgeRating.normalize))
  }

  /** A `<p><b>Label:</b> value</p>`, the label without its colon. */
  private def fact(row: Element): Option[(String, String)] =
    for {
      label <- Option(row.selectFirst("> b")).map(_.text.trim.stripSuffix(":").trim).filter(_.nonEmpty)
      value  = row.text.collapsedSpaces.stripPrefix(row.selectFirst("> b").text.collapsedSpaces).trim
      if value.nonEmpty
    } yield label -> value
}
