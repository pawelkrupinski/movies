package services.cinemas.uk

import java.time.{LocalDate, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, ScrapeHorizon}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of a Digitickets cinema category (Tower Mill, Heart of Hawick, captured 2026-12-07):
 *
 *  - the category page lists an event a film, each a link `/event-tickets/<id>?catID=<category>` titled "Ebenezer (12A) - from 11/12/26"
 *    (the run's first day, one day only for a single screening);
 *  - an event page repeats the title (`.event-info__header`) over the venue's own write-up (`.event-info__description`), a paragraph
 *    each: the certificate's note, a line a day ("Friday 4 December 14:00 &amp; 19:00", 24-hour, no year), "1h 55m Cert. 15", "Cast: ..."
 *    and the synopsis. The picture is the page's `og:image`.
 *
 * The write-up is the venue's own text, not the portal's session list, so a day it leaves out is a day this does not read. The opening
 * date is a run's start, never the film's year: it is only [[Movie.releaseYearUpperBound]]. No director, country, genre or trailer is offered.
 */
object DigiticketsCinemaParser {

  /** The event pages a category page links, each once, under the branch the category was asked for: a link without it lands on the portal's branch picker. */
  def eventPaths(category: String, categoryHtml: String): Seq[String] = {
    val branch = category.substring(category.indexOf('?') + 1).split('&').find(_.startsWith("branches.branchID=")).map("&" + _).getOrElse("")
    Jsoup.parse(categoryHtml).select("a[href^=/event-tickets/]").asScala.map(_.attr("href")).toSeq.distinct.map(_ + branch)
  }

  /** The film an event page describes with its screenings within the horizon of `today`; none when it prints none. */
  def event(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc        = Jsoup.parse(html)
    val printed    = doc.select(".event-info__header").asScala.headOption.map(_.text.plain).filter(_.nonEmpty)
      .getOrElse(throw new IllegalArgumentException(s"$url has no title — the portal changed"))
    val paragraphs = doc.select(".event-info__description p").asScala.map(_.text.plain).filter(_.nonEmpty).toSeq
    val (title, opening, titleCertificate) = titled(printed)
    val facts      = paragraphs.collectFirst { case Facts(time, rating) => (time.hoursAndMinutes, rating) }
    val showtimes  = paragraphs.flatMap(days(_, url, today)).filter(at => ScrapeHorizon.includes(today)(at.dateTime.toLocalDate)).sortBy(_.dateTime)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie     = UkText.movieTitled(title).copy(runtimeMinutes = facts.flatMap(_._1), releaseYearUpperBound = opening.map(_.getYear)),
      cinema    = cinema,
      posterUrl = Some(doc.select("meta[property=og:image]").attr("content")).filter(_.nonEmpty),
      filmUrl   = Some(url),
      synopsis  = paragraphs.find(text => text.length >= MinSynopsis && !Note.matches(text) && !Facts.matches(text) && !Cast.matches(text) && !Day.matches(text)),
      cast      = paragraphs.collectFirst { case Cast(names) => names.split(",").map(_.plain).filter(_.nonEmpty).toSeq }.getOrElse(Nil),
      showtimes = showtimes,
      ageRating = facts.map(_._2).orElse(titleCertificate).flatMap(AgeRating.normalize)))
  }

  private val MinSynopsis = 40
  private val Title    = """^(.*?)(?:\s*\((U|PG|12A?|15|18|R18)\))?(?:\s+-\s+(?:from\s+)?(\d{2})/(\d{2})/(\d{2}))?$""".r
  private val Facts    = """(?i)^((?:\d+\s*h(?:ours?|rs?)?)?\s*(?:\d+\s*m(?:in(?:ute)?s?)?)?)\s+Cert\.?\s+(\S+)\b.*$""".r
  private val Cast     = """(?i)^Cast:\s*(.+)$""".r
  private val Note     = """(?i)^Suitable for \d+ years.*""".r
  private val Day      = """(?i)^(Mon|Tue|Wed|Thu|Fri|Sat|Sun)[a-z]*\.?,?\s+\d{1,2}.*""".r
  private val Clock    = """\b(\d{1,2}):(\d{2})\b""".r

  /** The title without its certificate and run dates, the run's first day and the certificate the title carried. */
  private def titled(printed: String): (String, Option[LocalDate], Option[String]) = printed match {
    case Title(name, rating, day, month, year) =>
      (name.plain, Option(day).map(_ => LocalDate.of(2000 + year.toInt, month.toInt, day.toInt)), Option(rating))
    case _ => (printed, None, None)
  }

  /** The screenings a paragraph prints: a day and each 24-hour time after it ("Friday 4 December 14:00 &amp; 19:00"). */
  private def days(paragraph: String, url: String, today: LocalDate): Seq[Showtime] =
    UkPrintedDay.Pattern.findFirstMatchIn(paragraph).flatMap(UkPrintedDay.date(_, today)).toSeq.flatMap { day =>
      Clock.findAllMatchIn(paragraph).map(time => Showtime(day.atTime(LocalTime.of(time.group(1).toInt, time.group(2).toInt)), Some(url), None, Nil)).toSeq
    }
}
