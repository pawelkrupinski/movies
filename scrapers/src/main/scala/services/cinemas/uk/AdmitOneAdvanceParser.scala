package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeClock, ScrapeHorizon}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the "advance bookings" page of a Reel Admit One venue site (`<town>.reelcinemas.co.uk/<town>/advancebookings`):
 * a card per film with screenings on sale ahead, listing the film's first three ("Fri 04 Dec", "14:35", a booking link)
 * and, when it has more, a "Show More" link to the film's event page.
 *
 * {{{
 * <div class="…"><img src="/filmimages/banners/112291.jpg"><h2><a href="/morecambe/event/112291/hexed">Hexed</a></h2>
 *   <p>Running time: <span>109 mins</span></p>
 *   <div …><p>Fri 04 Dec</p><p>14:35</p><a href="/morecambe/booking/23387/hexed">Book Now</a></div> … (three)
 *   <a href="/morecambe/event/112291/hexed">Show More</a>
 * }}}
 *
 * A film with no banner of its own (an RBO season) shows the site's fallback picture, which is no poster.
 * A row names no year: it is the first date from `today` on that has the weekday ([[AdmitOneScheduleParser.dayOf]]).
 */
object AdmitOneAdvanceParser {

  /** One card: the film with the screenings the card lists, and the event page that lists the rest when the card cut it short. */
  final case class Card(film: CinemaMovie, moreAt: Option[String])

  private val Runtime = """Running time:\s*(\d+)""".r

  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[Card] = {
    val page = Jsoup.parse(html, url)
    require(page.selectFirst("div#panels") != null, s"no '#panels' on the Admit One page $url — the template changed")
    page.select("h2:has(a[href*=/event/])").asScala.toSeq.flatMap(title => card(title, cinema, today))
  }

  private def card(title: Element, cinema: Cinema, today: LocalDate): Option[Card] =
    Iterator.iterate(title.parent)(_.parent).takeWhile(_ != null).find(_.selectFirst("img[src]") != null).map { block =>
      Card(
        film = CinemaMovie(
          movie     = Movie(title = title.text.collapsedSpaces, runtimeMinutes = Runtime.findFirstMatchIn(block.text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)),
          cinema    = cinema,
          posterUrl = Option(block.selectFirst("img[src*=/filmimages/]")).map(_.attr("abs:src")).filter(_.nonEmpty),
          filmUrl   = Some(title.selectFirst("a[href]").attr("abs:href")),
          showtimes = block.select("div:has(> p):has(> a[href*=/booking/])").asScala.toSeq.flatMap(showtime(_, today))),
        moreAt = Option(block.selectFirst("a:matchesOwn(^\\s*Show More\\s*$)")).map(_.attr("abs:href")).filter(_.nonEmpty))
    }

  /** A row's screening: its day label, its time and its booking link. */
  private def showtime(row: Element, today: LocalDate): Option[Showtime] = {
    val cells = row.select("> p").asScala.map(_.text.trim).toSeq
    for {
      Seq(label, time) <- Some(cells.take(2)) if cells.size == 2
      day              <- AdmitOneScheduleParser.dayOf(label, today) if ScrapeHorizon.includes(today)(day)
      start            <- ScrapeClock.atClock(day, time)
      link             <- Option(row.selectFirst("a[href*=/booking/]"))
    } yield Showtime(dateTime = start, bookingUrl = Some(link.attr("abs:href")))
  }
}
