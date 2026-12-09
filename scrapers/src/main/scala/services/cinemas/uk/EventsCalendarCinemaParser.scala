package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Element, TextNode}
import play.api.libs.json.{JsObject, JsValue, Json}
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure parser for a cinema whose programme is a WordPress "The Events Calendar" calendar (Totnes Cinema, `totnescinema.co.uk/03`,
 * captured 2026-12-05): the plugin's public REST list `wp-json/tribe/events/v1/events`, one event a screening, 50 to a page.
 *
 * The cinema types each film's facts into the event itself:
 *
 *  - the title: `WILD HORSE NINE (15) 1h 57m MATINEE 4PM *WITH SUBTITLES FOR HARD OF HEARING*` — the film, its BBFC certificate in
 *    brackets, its running time, then the venue's own notes (the showing's hour, "*ENCORE SCREENING", "*80th ANNIVERSARY"). An event
 *    whose title carries no certificate is a gig or a jazz night, not a film;
 *  - the description: `Dir:`, `Cast:` and `Genre:` lines, the film's own words, the café and bar boilerplate, and a "WATCH THE
 *    TRAILER HERE" link;
 *  - `image.url` (the still), `url` (the event's page, where the screening is booked) and `start_date` (the venue's wall clock).
 *
 * The calendar states no year, country or original title. A theatre's calendar (Leatherhead) files a film as ONE all-day event whose
 * description lists each screening, a day with its time and booking link ("Sunday 10th January 2027, 6:00pm" ... BOOK NOW), and
 * types the rating and running time in bold ("Rating: 12A", "Running Time: 1 Hrs 56 Mins"), the title bare: those screenings
 * replace the event's own start, and the rating stands in for the title's certificate.
 */
object EventsCalendarCinemaParser {

  private val TitleWithCertificate =
    """(?is)^(.+?)\s*\(\s*(?:cert\s+)?(U|PG|12A|12|15|18|R18|TBC)\s*\)\s*(?:(\d{1,2})\s*h)?\s*(?:(\d{1,3})\s*m)?\s*(.*)$""".r
  private val Certificate = """(?i)U|PG|12A|12|15|18|R18|TBC""".r
  private val Subtitled = """(?i)subtitle""".r
  private val Boilerplate = """(?i)^(please note|watch the trailer|cafe opens|bar opens|film starts|doors)\b""".r
  /** A running time as a venue types it under "Running time": "2hrs 54 mins", "2hr 26mins", "1hr 23mins", "2hrs 4mins". */
  private val TypedRuntime = """(?i)\s*(?:(\d{1,2})\s*h(?:rs?|ours?)?)?\s*(?:(\d{1,3})\s*m(?:ins?|inutes?)?)?\s*""".r
  private val BareYear     = """(?:18|19|20)\d{2}""".r
  private val Trailer = """^https?://(?:www\.)?(?:youtube\.com/watch|youtu\.be/)\S+$""".r

  /** The page's total number of pages, 1 when it states none. */
  def totalPages(page: String): Int = (Json.parse(page) \ "total_pages").asOpt[Int].getOrElse(1)

  /** The films with their screenings from `today` on, over every page read. A page without `events` throws: that is an error
   *  answer, not an empty programme. */
  def films(pages: Seq[String], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val events = pages.flatMap(page => (Json.parse(page) \ "events").asOpt[Seq[JsObject]]
      .getOrElse(throw new IllegalStateException("no 'events' in the Events Calendar answer — the plugin changed")))
    val listed = events.flatMap(screenings(_, today))
    SlotsToMovies.fold(listed, _.title, _.showtime) { (title, group, showtimes) =>
      val first = group.first
      CinemaMovie(
        movie     = Movie(title = title, runtimeMinutes = first.runtime, releaseYear = first.year, genres = first.facts("Genre").flatMap(ScraperParse.listItems)),
        cinema    = cinema,
        posterUrl = first.poster,
        filmUrl   = first.page,
        synopsis  = first.synopsis,
        cast      = first.facts("Cast").flatMap(ScraperParse.creditItems),
        director  = (first.facts("Dir") ++ first.labelled.get("director")).flatMap(ScraperParse.creditItems),
        showtimes = showtimes,
        externalIds = first.id.map("eventscalendar" -> _).toMap,
        trailerUrl  = first.trailer,
        ageRating   = Some(first.certificate).flatMap(AgeRating.normalize))
    }
  }

  private case class Screening(title: String, certificate: String, runtime: Option[Int], year: Option[Int], facts: Map[String, Seq[String]], labelled: Map[String, String], synopsis: Option[String],
                               trailer: Option[String], poster: Option[String], page: Option[String], id: Option[String], showtime: Showtime)

  private def screenings(event: JsObject, today: LocalDate): Seq[Screening] = {
    val parsed = for {
      raw   <- text(event, "title").map(html => Jsoup.parse(html).text.collapsedSpaces)
      start <- text(event, "start_date").flatMap(s => TimeValue.of(LocalDateTime.parse(s.replace(' ', 'T'))))
      description = Jsoup.parse((event \ "description").asOpt[String].getOrElse("")).body
      labelled    = labelledValues(description)
      title <- titled(raw, labelled)
      page      = text(event, "url")
      listed    = printedShowtimes(description, today)
      showtimes = if (listed.nonEmpty) listed else Seq(Showtime(dateTime = start, bookingUrl = page, format = if (Subtitled.findFirstIn(title.notes).isDefined) List("SUB") else Nil))
    } yield showtimes.filter(showtime => ScrapeHorizon.includes(today)(showtime.dateTime.toLocalDate)).map(showtime => Screening(
      title       = title.name,
      certificate = title.certificate,
      runtime     = title.runtime.orElse(labelled.get("running time").flatMap(typedRuntime)),
      year        = description.select("strong").asScala.map(_.text.trim).find(BareYear.matches).map(_.toInt),
      facts       = facts(description),
      labelled    = labelled,
      synopsis    = synopsis(description),
      trailer     = description.select("a[href]").asScala.map(_.attr("href").trim).find(Trailer.findFirstIn(_).isDefined),
      poster      = (event \ "image" \ "url").asOpt[String].filter(_.nonEmpty),
      page        = page,
      id          = (event \ "id").asOpt[JsValue].map(_.toString),
      showtime    = showtime))
    parsed.toSeq.flatten
  }

  /** What an event's title and description say it is: the film's name, its certificate and, when the title types them, its running time and the venue's notes. */
  private case class FilmTitle(name: String, certificate: String, runtime: Option[Int], notes: String)

  /** The title "WILD HORSE NINE (15) 1h 57m MATINEE 4PM" read as a film; else a bare title whose description types a rating ("Rating: 12A"). None is no film: a gig or a jazz night. */
  private def titled(raw: String, labelled: Map[String, String]): Option[FilmTitle] =
    TitleWithCertificate.findFirstMatchIn(raw).map(m => FilmTitle(m.group(1).collapsedSpaces, m.group(2), minutes(m.group(3), m.group(4)), m.group(5)))
      .orElse(labelled.get("rating").orElse(labelled.get("cert")).filter(Certificate.matches).map(FilmTitle(raw, _, None, raw)))

  /** The screenings a description lists: each `div.column-group` a printed day with its time ("Sunday 10th January 2027, 6:00pm") and its booking link. */
  private def printedShowtimes(description: Element, today: LocalDate): Seq[Showtime] =
    description.select("div.column-group").asScala.toSeq.flatMap { group =>
      UkPrintedDay.slot(group.text.collapsedSpaces, today).map { case (day, time) =>
        Showtime(dateTime = day.atTime(time), bookingUrl = Option(group.selectFirst("a[href]")).map(_.attr("href")).filter(_.nonEmpty))
      }
    }

  /** "2hrs 54 mins" as 174; none when it is no time. */
  private def typedRuntime(text: String): Option[Int] = text match {
    case TypedRuntime(hours, rest) => minutes(hours, rest)
    case _                         => None
  }

  /** Each bold label of the description with the text up to the next line or label ("<strong>Cert:  </strong>15<br />"), or, in a bold
   *  that holds both ("<strong>Rating: 12A</strong>"), the text after its colon; the label lower-cased without its colon: Malvern Theatres
   *  types "Cert", "Running time" and (the French film centre's) "Director" so, the Leatherhead Theatre "Rating" and "Running Time". */
  private def labelledValues(description: Element): Map[String, String] =
    description.select("strong").asScala.flatMap { label =>
      val following = Iterator.iterate(label.nextSibling)(_.nextSibling).takeWhile(n => n != null && !n.nodeName.matches("br|strong"))
        .map { case t: TextNode => t.text; case e: Element => e.text; case _ => "" }.mkString.replace('\u00a0', ' ').collapsedSpaces
      val typed = label.text.replace('\u00a0', ' ').trim
      val (name, value) = if (following.nonEmpty) (typed, following) else typed.span(_ != ':') match { case (before, after) => (before, after.stripPrefix(":").trim) }
      Option.when(value.nonEmpty)(name.stripSuffix(":").trim.toLowerCase(Locale.ROOT) -> value)
    }.toList.groupMap(_._1)(_._2).view.mapValues(_.head).toMap

  /** "1h 46m" as 106; none when the title states no time. */
  private def minutes(hours: String, rest: String): Option[Int] =
    Some(Option(hours).fold(0)(_.toInt * 60) + Option(rest).fold(0)(_.toInt)).filter(_ > 0)

  /** The description's `Dir`, `Cast` and `Genre` lines, each a bold label then a colon. */
  private def facts(description: Element): Map[String, Seq[String]] =
    description.select("p").asScala.flatMap { p =>
      Option(p.selectFirst("strong")).map(label => label.text.trim -> p.text.stripPrefix(label.text).stripPrefix(":").trim).filter(_._2.nonEmpty)
    }.toList.groupMap(_._1)(_._2).view.mapValues(_.take(1)).toMap.withDefaultValue(Seq.empty)

  /** The film's own words: the plain paragraphs after the fact lines, up to the café, bar and trailer boilerplate; a description that
   *  nests its paragraphs in page-builder sections (Leatherhead's) gives the plain paragraphs before its first bold line. */
  private def synopsis(description: Element): Option[String] = {
    val paragraphs = description.children.asScala.toSeq.dropWhile(isFact)
      .takeWhile(p => p.tagName == "p" && !isBoilerplate(p) && !isFact(p)).map(_.text.collapsedSpaces)
    Some(paragraphs.filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty).orElse(nestedSynopsis(description))
  }

  private def nestedSynopsis(description: Element): Option[String] = {
    val paragraphs = description.select("p").asScala.toSeq.takeWhile(p => p.selectFirst("strong") == null).map(_.text.collapsedSpaces)
    Some(paragraphs.filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty)
  }

  private def isFact(p: Element): Boolean = p.tagName == "p" && p.children.asScala.headOption.exists(c => c.tagName == "strong" && p.text.startsWith(c.text))

  private def isBoilerplate(p: Element): Boolean =
    Boilerplate.findFirstIn(p.text.trim).isDefined || p.children.asScala.headOption.exists(c => (c.tagName == "em" || c.tagName == "strong") && c.text == p.text)

  private def text(node: JsValue, field: String): Option[String] = (node \ field).asOpt[String].map(_.trim).filter(_.nonEmpty)
}
