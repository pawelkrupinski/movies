package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeImages}
import services.cinemas.uk.UkText.plain
import tools.RegexText.rx

/**
 * Pure reading of a Ticket Tailor box office's public pages (captured 2026-12-06 at `tickettailor.com/events/gscimax` and
 * `/events/hailshampavilion`): the organiser's event list, an event's page and the page that lists the days it sells.
 *
 * The list prints a card per event with its title and, for an event on one day, that day; an event on several days says "Multiple
 * dates and times". So every event's `/select-date` page is read: it prints every day on sale and carries each day's times, with
 * their booking links, in a script (`selectableDates`, its text written with `\xHH` escapes). The days are therefore ONE request an
 * event, however many days it sells.
 */
private[uk] object TicketTailorPages {

  /** Where the box office's own pages and booking links are. */
  val Origin = "https://www.tickettailor.com"

  /** One card of an organiser's event list: the event's id and its title as Ticket Tailor prints it. */
  final case class Event(id: String, title: String)

  /** One time on sale and the page that books it. */
  final case class Occurrence(dateTime: LocalDateTime, bookingUrl: String)

  private val EventId   = """/events/[^/]+/(\d+)""".r
  private val Escape    = """\\x([0-9A-Fa-f]{2})""".r
  private val DayBlock  = """selectableDates\["(\d{4}-\d{2}-\d{2})"\]""".r
  private val TimeOfDay = rx"""(?s)url: "([^"]+)",.*?date_string: "\s*<var>${ScrapeClock.ClockParts}\s*([AaPp][Mm])</var>"""

  /** The events an organiser's list page prints, in its order. */
  def events(html: String): Seq[Event] =
    Jsoup.parse(html).select("h3.event__title a.event__link").asScala.toSeq.flatMap { link =>
      EventId.findFirstMatchIn(link.attr("href")).map(id => Event(id.group(1).nn, link.text.plain)).filter(_.title.nonEmpty) // `.nn`: the group is mandatory
    }

  /** Every time an event's `/select-date` page sells, with its booking page. An event that sells nothing (a page with no times) is none. */
  def occurrences(html: String): Seq[Occurrence] = {
    val script = Escape.replaceAllIn(Jsoup.parse(html).select("script").asScala.map(_.data).mkString("\n"), hex => Integer.parseInt(hex.group(1), 16).toChar.toString)
    script.split("var thisDate").toSeq.flatMap { block =>
      DayBlock.findFirstMatchIn(block).map(day => LocalDate.parse(day.group(1))).toSeq.flatMap(date =>
        TimeOfDay.findAllMatchIn(block).flatMap(time =>
          ScrapeClock.meridiemClockAt(time, 2, 4).map(clock => Occurrence(date.atTime(clock), s"$Origin${time.group(1)}"))).toSeq)
    }
  }

  /** An event page's description (the paragraphs about the film, joined by blank lines) and its picture, when it has them. */
  def description(html: String): (Option[String], Option[String]) = {
    val page = Jsoup.parse(html)
    val text = page.select(".event-page-description").asScala.headOption
      .map(_.select("p").asScala.map(_.wholeText.plain).filter(paragraph => paragraph.nonEmpty && !isNotice(paragraph)).mkString("\n\n")).filter(_.nonEmpty)
    (text, ScrapeImages.printedOgImage(page))
  }

  private val Notice = """(?i)^(please note|n\.b\.|\*|flashing|this work contains|there will be an additional|due to this)""".r

  /** A paragraph of the venue's house notes (prices, age-limit rules, warnings), not about the film. */
  private def isNotice(paragraph: String): Boolean = paragraph.contains("£") || Notice.findPrefixOf(paragraph).isDefined

  /** An event's title as Ticket Tailor billing prints it: the film, its format and certificate ("Dune: Part Three - IMAX 2D (12A)"). */
  final case class Billing(title: String, formats: List[String], certificate: Option[String])

  private val Certified = """(?i)^(.*?)\s*\((U|PG|12A?|15|18|R18)\)$""".r
  private val Imax      = """^(.*?)\s+-\s+(IMAX\b.*)$""".r
  private val Reissue   = """^(.*?)\s+Reissue$""".r

  def billing(raw: String): Billing = {
    val (named, certificate) = raw.plain match {
      case Certified(rest, cert) => (rest.nn, AgeRating.normalize(cert.nn.toUpperCase(Locale.ROOT))) // `.nn`: the pattern's groups bound here are mandatory
      case other                 => (other, None)
    }
    val (filmAndNote, imax) = named match {
      case Imax(film, format) => (film.nn, Some(format.nn.trim)) // `.nn`: the pattern's groups bound here are mandatory
      case other              => (other, None)
    }
    filmAndNote match {
      case Reissue(film) => Billing(film.nn, imax.fold(List("Reissue"))(List(_, "Reissue")), certificate) // `.nn`: the bound group is mandatory
      case film          => Billing(film, imax.toList, certificate)
    }
  }
}
