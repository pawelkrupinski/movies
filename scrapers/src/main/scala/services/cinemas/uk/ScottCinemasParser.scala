package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a Scott Cinemas venue's `/nowshowing` page (`<town>.scottcinemas.co.uk`: the chain's own PHP site, one
 * per venue, server-rendered, captured 2026-12-03 evening). The page has a panel for each of the next eight days and a
 * last one, "All Films / Advance Booking": a `film_card` for every film on sale with a `daywrap` ("Friday 4 December") of
 * time links for EVERY day it has screenings on, to the end of what the venue has put on sale (three weeks ahead,
 * 2026-12-23 at four venues). That panel is the venue's whole programme; the day panels repeat it.
 *
 * A time link carries its booking path (`/book-now/<film>/<performance>`; a passed performance is marked `expired`, a sold-out one has none), and a tooltip
 * with the screen, the running time and icons for what the performance offers (subtitles, audio description, Dolby Atmos,
 * wheelchair access, no free passes, recliners, autism friendly): the first three are formats the badges keep.
 * A card's `data-film` slug is its film page's (`/film/<slug>`, [[ScottFilmPage]]), which the listing leaves for the detail fetch.
 * A day is printed without its year: it is the first date from yesterday on that has the weekday and day
 * ([[AdmitOneScheduleParser.dayOf]]).
 */
object ScottCinemasParser {

  private val Minutes = """(\d+)\s*mins?""".r
  private val Formats = Map("subtitled" -> "Subtitled", "AD" -> "AD", "DOL" -> "ATMOS")

  /** The venue's films with every screening on sale from `today` on, one film once. */
  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page   = Jsoup.parse(html, base)
    val panels = page.select("div.schedule_day").asScala.toSeq
    val allFilms = panels.lastOption.filter(_ => page.select("div.schedule_nav_bar li").asScala.lastOption.exists(_.text.startsWith("All Films")))
      .getOrElse(throw new IllegalArgumentException(s"no 'All Films' panel on the Scott Cinemas page $base — the template changed"))
    val cards = allFilms.select("div.film_card").asScala.toSeq.flatMap(card(_, base, cinema, today))
    SlotsToMovies.mergeMovies(cards, _.movie.title)
  }

  private def card(card: Element, base: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] =
    Option(card.selectFirst("h3")).map(_.text.collapsedSpaces).filter(_.nonEmpty).map { title =>
      val links       = card.select("div.daywrap a.time").asScala.toSeq
      val description = Option(card.selectFirst("div.description")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      val cut         = description.filter(_.endsWith("..."))   // the site cuts a long synopsis at ~170 characters
      CinemaMovie(
        movie     = Movie(title = title, runtimeMinutes = links.flatMap(runtime).headOption),
        cinema    = cinema,
        posterUrl = Option(card.selectFirst("div.image_content[data-src]")).map(_.attr("data-src")).filter(_.nonEmpty),
        filmUrl   = Some(card.attr("data-film").trim).filter(_.nonEmpty).map(slug => s"${base.stripSuffix("/")}/film/$slug"),
        synopsis  = description.filter(_ => cut.isEmpty),
        showtimes = card.select("div.daywrap").asScala.toSeq.flatMap(day => dayOf(day, today).toSeq.flatMap(d => day.select("a.time").asScala.toSeq.flatMap(screening(_, d)))),
        ageRating = Option(card.selectFirst("img.age_cert[title]")).flatMap(img => AgeRating.normalize(img.attr("title").stripPrefix("Certificate "))),
        synopsisExcerpt = cut)
    }

  private def dayOf(day: Element, today: LocalDate): Option[LocalDate] =
    Option(day.selectFirst("h4")).flatMap(h => AdmitOneScheduleParser.dayOf(h.text, today.minusDays(1))).filter(ScrapeHorizon.includes(today))

  /** A time link as its day's screening: a passed performance (class `expired`) is none, a sold-out one is listed without its
   *  booking path (the site links no booking page for it). */
  private def screening(link: Element, day: LocalDate): Option[Showtime] =
    Option.when(!link.hasClass("expired"))(link).flatMap(_ => Option(link.selectFirst("span"))).flatMap(clock => ScrapeClock.atClock(day, clock.text)).map(start =>
      Showtime(
        dateTime   = start,
        bookingUrl = Option(link.attr("abs:href")).filter(_.contains("/book-now/")),
        room       = fact(link, "Screen").map("Screen " + _),
        format     = link.select(".perf_icons img[data-key]").asScala.toSeq.flatMap(icon => Formats.get(icon.attr("data-key"))).toList))

  private def runtime(link: Element): Option[Int] =
    fact(link, "Running Time").flatMap(Minutes.findFirstMatchIn(_)).flatMap(m => m.group(1).toIntOption).filter(_ > 0)

  /** A tooltip fact ("Screen: 2"). */
  private def fact(link: Element, label: String): Option[String] =
    link.select("div.toolinfo").asScala.find(_.ownText.startsWith(label)).flatMap(info => Option(info.selectFirst("b"))).map(_.text.trim).filter(_.nonEmpty)
}
