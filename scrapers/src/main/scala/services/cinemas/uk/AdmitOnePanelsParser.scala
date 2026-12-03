package services.cinemas.uk

import java.time.{Instant, LocalDate}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the Admit One venue sites that print a panel a day (Arc Cinemas' `<town>.arccinema.co.uk`, Movie
 * House's `moviehouse.co.uk/<town>/whatson`): the one page holds a `div.tab-content` per day the venue has published,
 * each a card per film with a time button per screening.
 *
 * {{{
 * <button class="tab" data-target="1796256000" …>                      Arc: a day tab names its panel by its timestamp
 * <button class="tab" data-target="0" value="1796256000" …>            Movie House: by its index, the timestamp its value
 * <div id="panel_1796256000" class="whatson_panel tab-content …">      Movie House: id="panel0"
 *   <h2><a href="/event/116680">Buddy</a></h2>  <img src="/ratings/UK/15sml.png" alt="15">
 *   <p>Running time: <span>117 mins</span></p>
 *   <a class="btn-perf perfButton" href="https://rotherham.admit-one.co.uk/tickets/?perfCode=34451">
 *     <span><img alt="3D icon"></span> 20:50 - <small>22:47</small></a>
 * }}}
 *
 * The timestamp is the day's midnight in the UK. Movie House prints each card twice (a desktop and a mobile layout):
 * a screening is told once by its day, time and booking link.
 */
object AdmitOnePanelsParser {

  private val Runtime  = """Running time:\s*(\d+)""".r
  /** A panel index (0, 1 …) is no timestamp: a target is one only past this (1973). */
  private val Timestamp = 100000000L
  private val Panel    = """panel_?(\d+)""".r
  private val IconAlt  = """(.*?)\s+icon""".r

  /** The page's panels as films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val slots = for {
      (panel, day) <- dayPanels(html, url, today)
      slot         <- slotsOf(panel, day)
    } yield slot
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.head.card, showtimes, cinema))
  }

  /** An event's own page (no film cards: the film is the page's): the showtimes of its day panels within the horizon of `today`. */
  def eventShowtimes(html: String, url: String, today: LocalDate): Seq[Showtime] =
    for {
      (panel, day) <- dayPanels(html, url, today)
      button       <- panel.select("a.perfButton[href]").asScala.toSeq
      showtime     <- showtimeOf(button, day).toSeq
    } yield showtime

  /** Each day panel of the page with its day, within the horizon of `today`. */
  private def dayPanels(html: String, url: String, today: LocalDate): Seq[(Element, LocalDate)] = {
    val page = Jsoup.parse(html, url)
    require(page.selectFirst("div#panels") != null, s"no '#panels' on the Admit One page $url — the template changed")
    val tabDays = days(page, today)
    page.select("div.tab-content[id^=panel]").asScala.toSeq.flatMap(panel => dayOf(panel, tabDays).map(panel -> _)).filter(p => ScrapeHorizon.includes(today)(p._2))
  }

  /** Each day tab's target → its day: the timestamp in the tab's `value` where it has one, else in its target (the
   *  midnight in the UK), else the date its label prints ("Today", "Tomorrow", "Sat 05 Dec": Parkway Barnsley). */
  private def days(page: org.jsoup.nodes.Document, today: LocalDate): Map[String, LocalDate] =
    page.select("button.tab[data-target]").asScala.flatMap(tab => dayOfTab(tab, today).map(tab.attr("data-target") -> _)).toMap

  private def dayOfTab(tab: Element, today: LocalDate): Option[LocalDate] =
    Seq(tab.attr("value"), tab.attr("data-target")).flatMap(_.toLongOption).find(_ > Timestamp).map(timestampDay)
      .orElse(tab.text.trim.toLowerCase(Locale.ROOT) match {
        case "today"    => Some(today)
        case "tomorrow" => Some(today.plusDays(1))
        case label      => AdmitOneScheduleParser.dayOf(label, today)
      })

  /** A panel's day: its tab's, else the timestamp its id names (a panel with no tab). */
  private def dayOf(panel: Element, tabDays: Map[String, LocalDate]): Option[LocalDate] =
    Panel.findFirstMatchIn(panel.id).flatMap(m => tabDays.get(m.group(1)).orElse(m.group(1).toLongOption.map(timestampDay)))

  private def timestampDay(seconds: Long): LocalDate = LocalDate.ofInstant(Instant.ofEpochSecond(seconds), TimeZones.UnitedKingdom)

  private def slotsOf(panel: Element, day: LocalDate): Seq[AdmitOneSlot] =
    for {
      button   <- panel.select("a.perfButton[href]").asScala.toSeq
      card     <- filmCard(button).toSeq
      title    <- Option(card.selectFirst("h2 a")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      showtime <- showtimeOf(button, day).toSeq
    } yield AdmitOneSlot(title, card, showtime)

  private def showtimeOf(button: Element, day: LocalDate): Option[Showtime] =
    ScrapeClock.atClock(day, button.text).map(start => Showtime(
      dateTime   = start,
      bookingUrl = Some(button.attr("abs:href")),
      format     = formats(button)))

  /** The film's card a screening button sits in: the nearest ancestor with the film's title link. */
  private def filmCard(button: Element): Option[Element] =
    Iterator.iterate(button.parent)(_.parent).takeWhile(_ != null).find(_.selectFirst("h2 a") != null)

  private def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = Runtime.findFirstMatchIn(card.text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst("img[src*=customFilmImages]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Option(card.selectFirst("h2 a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(card.selectFirst("img[src*=/ratings/][alt]")).flatMap(img => AgeRating.normalize(img.attr("alt")))
    )

  /** A screening's format tags: Arc's icons beside the time ("3D icon", "IMAX icon"), Movie House's red "SUBS" after it.
   *  The other icons (Arc's "Hypersense" brand, and the strands Kids Club, Arc Events, Silver Screen, Sensory Screening)
   *  are no format `ScreeningTokens` keeps. */
  private def formats(button: Element): List[String] = {
    val icons  = button.select("img[alt]").asScala.flatMap(img => IconAlt.findFirstMatchIn(img.attr("alt")).map(_.group(1))).flatMap(IconFormats.get)
    val suffix = Option(button.parent).flatMap(p => Option(p.selectFirst(".suffix_container"))).map(_.text.trim).filter(_ == "SUBS").map(_ => "Subtitled")
    (icons ++ suffix).toList.distinct
  }

  private val IconFormats: Map[String, String] = Map("3D" -> "3D", "IMAX" -> "IMAX")
}
