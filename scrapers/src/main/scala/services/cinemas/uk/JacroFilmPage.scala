package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeClock, ScrapeHorizon, ScraperParse}
import tools.Whitespace.collapsedSpaces
import services.cinemas.common.ScrapeRuntime

/**
 * Pure parser for a film's page on a Jacro-platform cinema site (Reel's `reelcinemas.co.uk/<town>/film/<id>/<slug>/`, WTW's
 * `wtwcinemas.co.uk/<town>/film/<id>/<slug>`: the Jacro WordPress cinema plugin on Tapos ticketing). Both print the same
 * block: `ul.movie-info` of `<li>`s, a label in an `i` (Reel) or a `strong` (WTW) then the value — Directed by, Starring,
 * Rating (Reel), Running time, Genre (Reel) — the synopsis in `div.plot`, and a YouTube trailer (an `iframe` or the
 * `a#trailerbtn` link). A film states the facts the venue filled in; a site that prints its rating as the certificate's picture
 * (Brecon, Abergavenny) still states it in the page's `span.certificate` badge.
 *
 * The page states no year, country or original title. A site's own film page ([[film]]: East Coast Cinema, Strand Belfast, The
 * Avenue Minehead) also holds the film's every screening, a `div.date-row` a day of time buttons ("Saturday, 5th December",
 * "10:10" or "1:30 pm"), and its UK release date (`Released 2026-11-11`: an opening, never a production year, so only
 * [[Movie.releaseYearUpperBound]]).
 */
object JacroFilmPage {

  private val Formats  = Map("3D" -> "3D", "Subtitled" -> "Subtitled")
  private val Released = """(\d{4})-\d{2}-\d{2}""".r

  def parse(html: String): FilmDetail = detail(Jsoup.parse(html))

  /** The film as a venue lists it, from its own page (`url`): title, poster, facts and every screening within the horizon of
   *  `today`. Facts the page leaves out stay empty. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page  = Jsoup.parse(html, url)
    val facts = factsOf(page)
    for
      title <- Option(page.selectFirst("h1, header h2")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      shown  = showtimes(page, today) if shown.nonEmpty
      info   = detail(page)
    yield CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = info.runtimeMinutes, genres = info.genres,
                         releaseYearUpperBound = facts.get("Released").flatMap(Released.findFirstMatchIn).map(_.group(1).nn.toInt)), // `.nn`: the group is mandatory
      cinema     = cinema,
      posterUrl  = Option(page.selectFirst("img.poster[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(url),
      synopsis   = info.synopsis,
      cast       = info.cast,
      director   = info.director,
      showtimes  = shown,
      trailerUrl = info.trailerUrl,
      ageRating  = info.ageRating)
  }

  /** Every screening on the page within the horizon of `today`: a `div.date-row` a day, a time button each. Reel's film page
   *  prints `a.show_time_in` (with a label beside it), a site's own `a.perfbtn`, whose performance popup (the row holds one
   *  a screening, each with the booking link its button has) names the screen. */
  def showtimes(page: Document, today: LocalDate): Seq[Showtime] =
    for
      row    <- page.select("div.date-row").asScala.toSeq
      day    <- Option(row.selectFirst("span")).flatMap(label => AdmitOneScheduleParser.dayOf(label.text.replace(",", ""), today)).toSeq if ScrapeHorizon.includes(today)(day)
      popups  = row.select("div.popup-details").asScala.flatMap(popup => Option(popup.selectFirst("div.book a[href]")).map(_.attr("abs:href") -> popup)).toMap
      button <- row.select("a.show_time_in[href], a.perfbtn[href]").asScala.toSeq
      shown  <- screening(button, day, popups.get(button.attr("abs:href")))
    yield shown

  /** A time button as the day's screening: its booking link, and the room its popup names and the format its label does. */
  def screening(button: Element, day: LocalDate, popup: Option[Element] = None): Option[Showtime] =
    ScrapeClock.meridiemClockIn(button.text).map { time =>
      val label = Option(button.parent).flatMap(wrap => Option(wrap.selectFirst(".show_time_label"))).map(_.text.trim)
      Showtime(
        dateTime   = day.atTime(time),
        bookingUrl = Some(button.attr("abs:href")),
        room       = popup.flatMap(popupFact(_, "Screen")),
        format     = label.flatMap(Formats.get).toList)
    }

  private def detail(page: Document): FilmDetail = {
    val facts = factsOf(page)
    FilmDetail(
      synopsis       = synopsis(page),
      director       = facts.get("Directed by").toSeq.flatMap(ScraperParse.creditItems),
      cast           = facts.get("Starring").toSeq.flatMap(ScraperParse.creditItems),
      genres         = facts.get("Genre").toSeq.flatMap(ScraperParse.creditItems).filterNot(_ == "None"),
      runtimeMinutes = facts.get("Running time").flatMap(ScrapeRuntime.firstNumberIn).filter(_ > 0),
      ageRating      = facts.get("Rating").flatMap(AgeRating.normalize).orElse(Option(page.selectFirst("span.certificate")).flatMap(badge => AgeRating.normalize(badge.text))),
      trailerUrl     = trailer(page))
  }

  private def factsOf(page: Document): Map[String, String] = page.select("ul.movie-info li").asScala.flatMap(fact).toMap

  /** A row of the screening's popup ("Screen:" "Screen 3"); none where its value is empty. */
  private def popupFact(popup: Element, label: String): Option[String] =
    popup.select("p").asScala.map(_.select("span")).collectFirst {
      case spans if spans.size == 2 && spans.first.text.trim.stripSuffix(":") == label => spans.get(1).text.trim
    }.filter(_.nonEmpty)

  /** A `<li><i>Label</i> value</li>` or `<li><strong>Label:</strong> value</li>`. */
  private def fact(item: Element): Option[(String, String)] =
    for
      label <- Option(item.selectFirst("i, strong")).map(_.text.trim.stripSuffix(":").trim).filter(_.nonEmpty)
      value  = item.ownText.collapsedSpaces
      if value.nonEmpty
    yield label -> value

  /** The plot's text without the facts list a Reel page nests in it. */
  private def synopsis(page: Document): Option[String] =
    Option(page.selectFirst("div.plot")).map { plot =>
      val prose = plot.clone()
      prose.select("ul").remove()
      prose.text.collapsedSpaces
    }.filter(_.nonEmpty)

  private def trailer(page: Document): Option[String] =
    Option(page.selectFirst("iframe[src*=youtube.com/embed], a[href*=youtube.com/embed]"))
      .map(link => if link.tagName == "iframe" then link.attr("src") else link.attr("href")).map(_.trim.replaceFirst("%20title=.*$", "")).filter(_.nonEmpty)   // the Stag's link runs its `title` attribute into the address


}
