package services.cinemas.uk

import java.time.{Instant, LocalDate}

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
  private val Panel    = """panel_?(\d+)""".r
  private val IconAlt  = """(.*?)\s+icon""".r

  private final case class Slot(title: String, card: Element, showtime: Showtime)

  /** The page's panels as films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    require(page.selectFirst("div#panels") != null, s"no '#panels' on the Admit One page $url — the template changed")
    val panelTimestamps = timestamps(page)
    val slots = for {
      panel <- page.select("div.tab-content[id^=panel]").asScala.toSeq
      day   <- dayOf(panel, panelTimestamps).toSeq if ScrapeHorizon.includes(today)(day)
      slot  <- slotsOf(panel, day)
    } yield slot
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.head.card, showtimes, cinema))
  }

  /** Each day tab's target → the timestamp its panel is for: the `value` where the tab has one, else the target. */
  private def timestamps(page: org.jsoup.nodes.Document): Map[String, String] =
    page.select("button.tab[data-target]").asScala.map(tab => tab.attr("data-target") -> Some(tab.attr("value")).filter(_.nonEmpty).getOrElse(tab.attr("data-target"))).toMap

  private def dayOf(panel: Element, timestamps: Map[String, String]): Option[LocalDate] =
    Panel.findFirstMatchIn(panel.id).flatMap { m =>
      Try(timestamps.getOrElse(m.group(1), m.group(1)).toLong).toOption
        .map(seconds => LocalDate.ofInstant(Instant.ofEpochSecond(seconds), TimeZones.UnitedKingdom))
    }

  private def slotsOf(panel: Element, day: LocalDate): Seq[Slot] =
    for {
      button <- panel.select("a.perfButton[href]").asScala.toSeq
      card   <- filmCard(button).toSeq
      title  <- Option(card.selectFirst("h2 a")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      start  <- ScrapeClock.atClock(day, button.text).toSeq
    } yield Slot(title, card, Showtime(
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

  /** A screening's format tags: Arc's icons beside the time ("3D icon", "IMAX icon", "Hypersense icon"), Movie House's
   *  red "SUBS" after it. The icons of a programme strand (Kids Club, Arc Events, Silver Screen) are not formats. */
  private def formats(button: Element): List[String] = {
    val icons  = button.select("img[alt]").asScala.flatMap(img => IconAlt.findFirstMatchIn(img.attr("alt")).map(_.group(1))).flatMap(IconFormats.get)
    val suffix = Option(button.parent).flatMap(p => Option(p.selectFirst(".suffix_container"))).map(_.text.trim).filter(_ == "SUBS").map(_ => "Subtitled")
    (icons ++ suffix).toList.distinct
  }

  private val IconFormats: Map[String, String] = Map(
    "3D" -> "3D", "IMAX" -> "IMAX", "Hypersense" -> "Hypersense", "Sensory Screening" -> "Relaxed"
  )
}
