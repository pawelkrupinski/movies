package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for an Admit One venue site on the platform's older markup (The Mallard, Guernsey): `/whatson/all` is one
 * `OLCT_movieTimesInnerWrapper` a film, its table a row a day with a cell a screening, so one request is the venue's whole programme.
 *
 * {{{
 * <div class="OLCT_movieTimesInnerWrapper">
 *   <h3><a href="…?p=details&eventCode=109016">André Rieus 2026 Christmas Concert</a></h3>
 *   <p>Rating: U / Run Time: 165 mins.</p>  <img src="https://images.admit-one.eu//filmimages/small/109016.jpg">
 *   <table><tr><th>Saturday 05 December 2026</th><td><a href="…?p=tickets&perfCode=45331">15:15</a></td>
 *     <td><span class="soldOut">18:00</span></td> <td class="noPerfHolder">&nbsp;</td> …</tr> <th>…</th>…   (later rows have no &lt;tr&gt;)
 * }}}
 *
 * A sold-out time is a span with no booking link: still a screening, told without one.
 */
object AdmitOneTimesParser {

  private val Rating = """Rating:\s*(\S+)""".r

  /** The page's films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    require(Option(page.selectFirst("div.OLCT_movieTimesContainer")).isDefined, s"no film times on the Admit One page $url — the template changed")
    val slots = for {
      card  <- page.select("div.OLCT_movieTimesInnerWrapper").asScala.toSeq
      title <- Option(card.selectFirst("h3 a")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      row   <- card.select("table tr").asScala.toSeq
      day   <- Option(row.selectFirst("th")).flatMap(th => AdmitOneScheduleParser.dayOf(th.text, today)).toSeq if ScrapeHorizon.includes(today)(day)
      cell  <- row.select("td:not(.noPerfHolder)").asScala.toSeq
      start <- ScrapeClock.atClock(day, cell.text).toSeq
    } yield AdmitOneSlot(title, card, Showtime(dateTime = start, bookingUrl = Option(cell.selectFirst("a[href]")).map(_.attr("abs:href"))))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.first.card, showtimes, cinema))
  }

  private def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    AdmitOneSlot.film(title, card, showtimes, cinema,
      poster    = Option(card.selectFirst("img[src]")),
      link      = Option(card.selectFirst("h3 a[href]")),
      ageRating = Rating.findFirstMatchIn(card.text).flatMap(m => AgeRating.normalize(m.group(1))))
}
