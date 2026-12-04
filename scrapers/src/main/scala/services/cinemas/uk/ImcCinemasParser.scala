package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Element, TextNode}
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a cinema's full-schedule page on IMC Cinemas' own site (`imc.ie/Schedule/<Town>/`, server-rendered
 * WordPress): a `div.film_card` per film title ("Avengers: Doomsday" and "Avengers: Doomsday LUXX" are two cards), whose
 * `div.film_card_times` is an `h3` per day ("Sat 5 December": no year) followed by the day's `a.times_button` links to
 * the booking site. The card carries the poster, the BBFC certificate (an image named after it), the release date, the
 * running time, the director, the writer (the model has no field for one) and the cast, the synopsis and a YouTube trailer. A time's
 * classes name its hall (`f_hallCode-2`) and its format (`f_3D`, `f_seating-lux`, `f_screen-galactic`, `f_kidsclub`,
 * `f_soholounge`). The "Release Date" is the cinema's own: a re-release's is its re-release ("Elf - 2003": 2026-12-05), so its
 * year is only the latest the film can be from: [[Movie.releaseYearUpperBound]], never `releaseYear`.
 *
 * A day printed without a year is the first date from `today` on that has the weekday ([[AdmitOneScheduleParser.dayOf]]).
 */
object ImcCinemasParser {

  private val Minutes  = """(\d+)\s*minutes?""".r
  private val Year     = """(\d{4})""".r
  private val Hall     = """f_hallCode-0*(\d+)""".r
  private val Formats  = Map("f_3D" -> "3D", "f_seating-lux" -> "LUXX", "f_screen-galactic" -> "Galactic", "f_kidsclub" -> "Kids Club", "f_soholounge" -> "Soho Lounge")
  private val Rating   = """/bbfc/([A-Za-z0-9]+)\.svg""".r

  /** The page's films, with their showtimes within the horizon of `today`; a film with none left is no film. */
  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, base)
    require(page.selectFirst("div.page-schedule") != null, s"no '.page-schedule' on the IMC page $base — the template changed")
    page.select("div.film_card").asScala.toSeq.flatMap(card => film(card, cinema, today))
  }

  private def film(card: Element, cinema: Cinema, today: LocalDate): Option[CinemaMovie] =
    for {
      title     <- Option(card.selectFirst("h2")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      showtimes  = screenings(card, today)
      if showtimes.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = fact(card, "Runtime").flatMap(minutes), releaseYearUpperBound = fact(card, "Release Date").flatMap(Year.findFirstIn).map(_.toInt)),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst("img.poster_image[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      synopsis  = Option(card.selectFirst("div.film_card_text")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      trailerUrl = Option(card.selectFirst("iframe[src*=youtube]")).map(_.attr("src")).filter(_.nonEmpty),
      cast      = fact(card, "Starring").toSeq.flatMap(people),
      director  = fact(card, "Director").toSeq.flatMap(people),
      showtimes = showtimes,
      ageRating = card.select("div.ratings img[src]").asScala.flatMap(img => Rating.findFirstMatchIn(img.attr("src"))).map(_.group(1)).filterNot(_ == "BBFC").flatMap(AgeRating.normalize).headOption)

  /** Each time link under the `h3` of its day, in the page's order. */
  private def screenings(card: Element, today: LocalDate): Seq[Showtime] = {
    val (_, found) = card.select("div.film_card_times h3, div.film_card_times a.times_button[href]").asScala.foldLeft((Option.empty[LocalDate], Vector.empty[Showtime])) {
      case ((_, shown), heading) if heading.tagName == "h3" => (AdmitOneScheduleParser.dayOf(heading.text, today), shown)
      case ((Some(day), shown), link) if ScrapeHorizon.includes(today)(day) => (Some(day), shown ++ screening(link, day))
      case (state, _) => state
    }
    found
  }

  private def screening(link: Element, day: LocalDate): Option[Showtime] =
    ScrapeClock.atClock(day, link.text).map { start =>
      Showtime(dateTime = start, bookingUrl = Some(link.attr("href").trim),
        room = link.classNames.asScala.collectFirst { case Hall(number) => s"Screen $number" },
        format = link.classNames.asScala.flatMap(Formats.get).toList)
    }

  /** A "<b>Label:</b> value<br>" line of the card's details. */
  private def fact(card: Element, label: String): Option[String] =
    card.select("div.film_card_details b").asScala.find(_.text.stripSuffix(":") == label)
      .flatMap(b => Option(b.nextSibling).collect { case text: TextNode => text.text.trim }).filter(_.nonEmpty)

  private def people(list: String): Seq[String] = list.split(",").toSeq.map(_.collapsedSpaces).filter(_.nonEmpty)

  private def minutes(text: String): Option[Int] = Minutes.findFirstMatchIn(text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)
}
