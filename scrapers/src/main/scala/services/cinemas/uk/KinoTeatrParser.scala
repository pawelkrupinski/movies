package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScrapeClock, ScrapeImages, ScraperParse}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of Kino-Teatr's day-to-day page (`kino-teatr.co.uk`, St Leonards-on-Sea, captured 2026-12-06): a Wix repeater with one
 * card for each event of the house, films beside concerts, talks and jazz breakfasts. A card holds its poster, a "Buy Now" link to the
 * event's TicketSource page (none on a free event), a heading paragraph, the description and a paragraph of the days with the prices.
 *
 * A FILM's heading paragraph has two lines: the title, then the house's facts line, "Poland/Germany/Italy/France 2026, 12A, 82 mins,
 * drama" (production countries, year, certificate, running time, genres; a "+ director's Q&A" after a genre is the evening's note).
 * A card without that line is not a film and is left out. The days are typed with their weekday and no year ("Wednesday December 9th
 * at 7.30pm, Thursday December 10th at 7.30pm & Saturday December 12th at 12pm, 3pm & 7.30pm"): [[UkPrintedDay]] places each in the
 * year its weekday falls in, and every time after "at" up to the next day is a showing of it. Director and cast are written into the
 * description's prose, not in fields: they are not read.
 */
object KinoTeatrParser {

  private final case class Facts(countries: Seq[String], year: Int, certificate: String, runtime: Int, genres: Seq[String])

  private val FactsLine = """(?i)^(.*?)\s+((?:19|20)\d\d),\s*([^,]+?),\s*(\d+)\s*mins?(?:,\s*(.+))?$""".r
  private val Clock     = """(?i)\b(\d{1,2})(?:[.:](\d\d))?\s*([ap])m\b""".r
  private val NoteAfterGenre = """\s+\+\s+.*$""".r

  /** The page's films from `today` on, one card each. A page with no cards is a broken page, not an empty programme: it throws. */
  def films(html: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val cards = Jsoup.parse(html, origin + "/").select("[role=listitem]").asScala.toSeq
    require(cards.nonEmpty, "Kino-Teatr's page has no event cards: the site changed")
    cards.flatMap(film(_, cinema, today)).sortBy(_.movie.title)
  }

  private def film(card: Element, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val lines = ScraperParse.blockLinesOf(card).map(blank).filter(_.nonEmpty)
    val at    = lines.indexWhere(line => factsOf(line).isDefined)
    for
      title     <- lines.lift(at - 1).filter(_ => at > 0)
      facts     <- factsOf(lines(at))
      schedule  <- lines.zipWithIndex.drop(at + 1).findLast { case (line, _) => UkPrintedDay.MonthFirstPattern.findFirstIn(line).isDefined }
      booking    = Option(card.selectFirst("a[href*=ticketsource.com]")).map(_.absUrl("href")).filter(_.nonEmpty)
      showtimes  = showings(schedule._1.takeWhile(_ != '£'), today).filter(day => ScrapeHorizon.includes(today)(day.toLocalDate)).map(Showtime(_, booking, None, Nil))
      if showtimes.nonEmpty
    yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = Some(facts.runtime), releaseYear = Some(facts.year), countries = facts.countries, genres = facts.genres),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst("img")).flatMap(ScrapeImages.largestImageUrl),
      filmUrl   = booking,
      synopsis  = Some(lines.slice(at + 1, schedule._2).mkString("\n\n")).filter(_.nonEmpty),
      showtimes = showtimes.distinctBy(_.dateTime).sortBy(_.dateTime),
      ageRating = AgeRating.normalize(facts.certificate))
  }

  private def blank(text: String): String = text.replace("​", "").plain

  private def factsOf(line: String): Option[Facts] = line.plain match {
    case FactsLine(countries, year, certificate, runtime, genres) =>
      Some(Facts(ScraperParse.listItems(countries.nn), year.nn.toInt, certificate.nn.trim, runtime.nn.toInt, // `.nn`: the pattern's groups bound here are mandatory
        Option(genres).map(NoteAfterGenre.replaceFirstIn(_, "")).toSeq.flatMap(ScraperParse.commaItems)))
    case _ => None
  }

  /** Every showing the days paragraph prints: each day's times are the clocks between it and the next day. */
  private def showings(text: String, today: LocalDate): Seq[LocalDateTime] = {
    val days = UkPrintedDay.MonthFirstPattern.findAllMatchIn(text).toSeq
    days.zipWithIndex.flatMap { case (day, index) =>
      val times = text.substring(day.end, days.lift(index + 1).map(_.start).getOrElse(text.length))
      UkPrintedDay.monthFirstDate(day, today).toSeq.flatMap(date => Clock.findAllMatchIn(times).flatMap(time(_)).map(date.atTime))
    }
  }

  private def time(clock: scala.util.matching.Regex.Match): Option[LocalTime] =
    ScrapeClock.clock(clock.group(1).nn, Option(clock.group(2)).getOrElse("0")).map { time => // `.nn`: the group is mandatory
      if time.getHour > 12 then time else time.withHour(time.getHour % 12 + (if clock.group(3).nn.equalsIgnoreCase("p") then 12 else 0)) // `.nn`: the group is mandatory
    }
}
