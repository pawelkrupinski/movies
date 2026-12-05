package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of a Veezi site's sessions page (`ticketing.eu.veezi.com/sessions/?siteToken=…`: the Marsh Academy's Cinemarsh,
 * the Gateway Ross-on-Wye, the Zeffirellis group's three sites), captured 2026-12-05. The page holds the whole programme twice, by
 * date and by film; the by-film panel (`#sessionsByFilmConent`) is read, a block a film with its poster, certificate, synopsis and
 * a `date-container` a day, each time a link to the session's purchase page (a sold-out session has no link and says so):
 *
 * {{{
 * <div class="film" id="ST00000582"><img class="poster" src="/Media/Poster?siteToken=…&code=0000001027" alt="Avengers: Doomsday">
 *   <h3 class="title">Avengers: Doomsday</h3><p><span class="censor">12A</span>moderate violence</p>
 *   <p class="film-desc">…</p>
 *   <div class="sessions"><div class="date-container"><h4 class="date">Friday 18, December</h4>
 *     <ul class="session-times"><li><a href="/purchase/5236?siteToken=…"><time>1:00 PM</time></a></li></ul></div></div></div>
 * }}}
 *
 * The day carries no year ([[AdmitOneScheduleParser.dayOf]]). The page offers no runtime, director, cast, genre or trailer, and a film with no poster shows Veezi's placeholder, which is no poster.
 */
object VeeziSessionsParser {

  /** The picture Veezi shows for a film with no poster uploaded. */
  private val NoPoster = "/Content/Images/filmdefault.png"

  /** The venue's name as the page's title gives it ("Fellinis Show Times"). */
  def siteName(html: String): Option[String] =
    Option(Jsoup.parse(html).title).map(_.replaceFirst("""(?i)\s*show\s*times\s*$""", "").collapsedSpaces).filter(_.nonEmpty)

  /** The films with a screening within the horizon of `today`, each once, `room` on every session when the venue is one of several sites. */
  def films(html: String, origin: String, cinema: Cinema, today: LocalDate, room: Option[String]): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, origin)
    val byFilm = Option(page.getElementById("sessionsByFilmConent")).getOrElse(throw new IllegalStateException(s"no 'sessionsByFilmConent' on the Veezi page $origin — the template changed"))
    byFilm.select("div.film").asScala.toSeq.flatMap(film(_, cinema, today, room))
  }

  private def film(block: Element, cinema: Cinema, today: LocalDate, room: Option[String]): Option[CinemaMovie] =
    for {
      title <- Option(block.selectFirst("h3.title")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      shown  = showtimes(block, today, room) if shown.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title = title),
      cinema    = cinema,
      posterUrl = Option(block.selectFirst("img.poster[src]")).map(_.absUrl("src")).filter(poster => poster.nonEmpty && !poster.contains(NoPoster)),
      synopsis  = Option(block.selectFirst("p.film-desc")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      ageRating = Option(block.selectFirst("span.censor")).flatMap(censor => AgeRating.normalize(censor.text)),
      showtimes = shown)

  private def showtimes(block: Element, today: LocalDate, room: Option[String]): Seq[Showtime] =
    for {
      container <- block.select("div.date-container").asScala.toSeq
      day       <- Option(container.selectFirst("h4.date")).flatMap(heading => AdmitOneScheduleParser.dayOf(heading.text.replace(",", ""), today)).toSeq if ScrapeHorizon.includes(today)(day)
      session   <- container.select("ul.session-times > li").asScala.toSeq
      time      <- Option(session.selectFirst("time")).flatMap(time => ScrapeClock.meridiemClockIn(time.text)).toSeq
    } yield Showtime(
      dateTime   = day.atTime(time),
      bookingUrl = Option(session.selectFirst("a[href]")).map(_.absUrl("href")).filter(_.nonEmpty),
      room       = room,
      format     = session.select("span.screen-attribute").asScala.toList.map(_.text.collapsedSpaces).filter(attribute => attribute.nonEmpty && !attribute.equalsIgnoreCase("SOLD OUT")))
}
