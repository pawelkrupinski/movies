package services.cinemas.uk

import java.time.LocalDate
import java.time.format.DateTimeFormatter

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the pages of a Reel Cinemas Jacro site (`reelcinemas.co.uk/<town>/`: the Jacro WordPress cinema plugin
 * on Reel's ticketing), server-rendered:
 *
 *  - `whatson/`: the rolling window (three weeks from today, 2026-12-03). A `div.nowshowing_film_box_outer.nowshowingslider_<yyyyMMdd>`
 *    per film and day, each time an `a.show_time_in` with its booking link and, beside it, a label ("3D", "Subtitled",
 *    "Relaxed", "Movie Madness" ...). The page prints every box twice (a desktop and a mobile group): a screening is told once.
 *  - `comingsoon/`: a `div.grid-column` per film not yet released, listing its first three screenings ("Fri 04 Dec",
 *    "14:35", a booking link): a film with three may have more, on its page.
 *  - `film/<id>/<slug>/`: every screening of the film, a `div.date-row` per day ("Sunday, 13th December") of time buttons,
 *    and the film's rating and running time.
 *
 * A day printed without a year is the first date from `today` on that has the weekday ([[AdmitOneScheduleParser.dayOf]]).
 */
object ReelJacroParser {

  /** A film of the coming-soon page: the film with the screenings its card lists, and whether the card is full. */
  final case class Upcoming(film: CinemaMovie, cardFull: Boolean)

  /** How many screenings a coming-soon card lists: a card with that many may be cutting its film's list short. */
  val CardScreenings = 3

  private val DayClass = """nowshowingslider_(\d{8})""".r
  private val Minutes  = """(\d+)\s*mins?""".r
  private val Formats  = Map("3D" -> "3D", "Subtitled" -> "Subtitled")

  /** The what's-on window's films with their showtimes within the horizon of `today`. */
  def whatsOn(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, base)
    require(page.selectFirst("div.reel_ticket_lists") != null, s"no '.reel_ticket_lists' on the Reel page $base — the template changed")
    val days = for {
      box   <- page.select("div.nowshowing_film_box_outer").asScala.toSeq
      day   <- dayOf(box) if ScrapeHorizon.includes(today)(day)
      title <- titleOf(box)
    } yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = Option(box.selectFirst(".run_time")).flatMap(runtime)),
      cinema    = cinema,
      posterUrl = Option(box.selectFirst(".reel_picture img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = filmUrlOf(box),
      showtimes = box.select("a.show_time_in[href]").asScala.toSeq.flatMap(screening(_, day)),
      ageRating = rating(box.selectFirst(".reel_title img[alt]")))
    SlotsToMovies.mergeMovies(days, _.movie.title)
  }

  /** The coming-soon page's films that list screenings. */
  def comingSoon(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[Upcoming] = {
    val page = Jsoup.parse(html, base)
    require(page.selectFirst("div.coming-soon-group") != null, s"no '.coming-soon-group' on the Reel page $base — the template changed")
    for {
      card      <- page.select("div.coming-soon-group > div.grid-column").asScala.toSeq
      title     <- titleOf(card)
      columns    = card.select("div.booking-show-column").asScala.toSeq
      showtimes  = columns.flatMap(listed(_, today))
      if showtimes.nonEmpty
    } yield Upcoming(
      CinemaMovie(
        movie     = Movie(title = title),
        cinema    = cinema,
        posterUrl = Option(card.selectFirst(".booking-show-img img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
        filmUrl   = filmUrlOf(card),
        showtimes = showtimes),
      cardFull = columns.size >= CardScreenings)
  }

  /** `film` with what its own page says: every screening of the film within the horizon of `today`, its running time and
   *  its rating (a film's page is the only place a coming-soon film has them). */
  def withFilmPage(film: CinemaMovie, html: String, today: LocalDate): CinemaMovie = {
    val page  = Jsoup.parse(html, film.filmUrl.getOrElse(""))
    val facts = page.select("ul.movie-info li").asScala.map(li => li.select("i").text.trim -> li.ownText.trim).toMap
    val showtimes = for {
      row     <- page.select("div.date-row").asScala.toSeq
      day      <- Option(row.selectFirst("span")).flatMap(label => AdmitOneScheduleParser.dayOf(label.text.replace(",", ""), today)).toSeq if ScrapeHorizon.includes(today)(day)
      button   <- row.select("a.show_time_in[href]").asScala.toSeq
      showtime <- screening(button, day)
    } yield showtime
    film.copy(
      movie     = film.movie.copy(runtimeMinutes = film.movie.runtimeMinutes.orElse(facts.get("Running time").flatMap(minutes))),
      showtimes = showtimes,
      ageRating = film.ageRating.orElse(facts.get("Rating").flatMap(AgeRating.normalize)))
  }

  /** The films whose own pages are worth reading: those of the window (a film may run on past it) and those of full
   *  coming-soon cards; the rest have every screening in hand. One film once, by its page. */
  def pagesToRead(window: Seq[CinemaMovie], upcoming: Seq[Upcoming]): Seq[CinemaMovie] =
    (window ++ upcoming.filter(_.cardFull).map(_.film)).filter(_.filmUrl.isDefined).distinctBy(filmId)

  /** One film per Reel film id, from the window, the pages read and the coming-soon cards, in that order of say. */
  def merge(films: Seq[CinemaMovie]): Seq[CinemaMovie] = SlotsToMovies.mergeMovies(films, filmId)

  private def filmId(film: CinemaMovie): String = film.filmUrl.flatMap(FilmPath.findFirstMatchIn(_).map(_.group(1))).getOrElse(film.movie.title)

  private val FilmPath = """/film/(\d+)/""".r

  private def dayOf(box: Element): Option[LocalDate] =
    box.classNames.asScala.collectFirst { case DayClass(day) => day }.flatMap(day => Try(LocalDate.parse(day, DateTimeFormatter.BASIC_ISO_DATE)).toOption)

  private def titleOf(card: Element): Option[String] = Option(card.selectFirst("h2 a")).map(_.text.collapsedSpaces).filter(_.nonEmpty)

  private def filmUrlOf(card: Element): Option[String] = Option(card.selectFirst("h2 a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty)

  private def rating(img: Element | Null): Option[String] = Option(img).flatMap(i => AgeRating.normalize(i.attr("alt")))

  private def runtime(element: Element): Option[Int] = minutes(element.text)

  private def minutes(text: String): Option[Int] = Minutes.findFirstMatchIn(text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)

  /** A time button as the day's screening, with the format its label names. */
  private def screening(button: Element, day: LocalDate): Option[Showtime] =
    ScrapeClock.atClock(day, button.text).map { start =>
      val label = Option(button.parent).flatMap(wrap => Option(wrap.selectFirst(".show_time_label"))).map(_.text.trim)
      Showtime(dateTime = start, bookingUrl = Some(button.attr("abs:href")), format = label.flatMap(Formats.get).toList)
    }

  /** A coming-soon card's row ("Fri 04 Dec", "14:35", Book Now). */
  private def listed(column: Element, today: LocalDate): Option[Showtime] = {
    val cells = column.select("p").asScala.map(_.text.trim).toSeq
    for {
      label <- cells.headOption
      time  <- cells.lift(1)
      day   <- AdmitOneScheduleParser.dayOf(label, today) if ScrapeHorizon.includes(today)(day)
      start <- ScrapeClock.atClock(day, time)
      link  <- Option(column.selectFirst("a[href]"))
    } yield Showtime(dateTime = start, bookingUrl = Some(link.attr("abs:href")))
  }
}
