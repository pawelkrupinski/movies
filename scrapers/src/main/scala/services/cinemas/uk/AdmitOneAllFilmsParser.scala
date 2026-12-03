package services.cinemas.uk

import java.time.LocalDate
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the Admit One venue sites whose home page shows only the next few days as panels (Dome Worthing, Forest
 * Walthamstow, Genesis Whitechapel, The Island Lytham, Lockworks Wolverhampton, Majestic King's Lynn, Royal Sutton Coldfield,
 * Wellington Orbit) but whose `/whatson/all` page prints a card per film with EVERY day it plays: one request is the venue's
 * whole programme.
 *
 * {{{
 * <div class="grid grid-cols-10 …">
 *   <div class="col-span-3 …"><img src="https://images.admit-one.eu//filmimages/small/109016.jpg"></div>
 *   <div class="col-span-7 …"><h1 class="pb-2"> André Rieu's 2026 Christmas Concert: Let It Snow </h1>   (Genesis: <h1><a href="/event/114209">…)
 *     <p><img src="/ratings/UK/12Alrg.png"> Running time: <span>165 mins</span></p>
 *     <div class="hidden md:block">
 *       <div>Saturday 05 December 2026<div class="grid grid-cols-4 …">
 *         <a class="btn-primary …" href="https://domeworthing.admit-one.co.uk/performance/13090/">15:00</a></div></div> … </div></div>
 *   <div class="col-span-10 block md:hidden"> the same days again </div>
 * }}}
 *
 * A day's heading names its year ([[AdmitOneScheduleParser.dayOf]]). The days are printed twice (a desktop and a mobile copy):
 * a screening is told once by its time and booking link.
 */
object AdmitOneAllFilmsParser {

  private val Runtime  = """Running time:\s*(\d+)""".r
  /** A rating picture is named for the certificate and its size: `12Alrg.png`; `tbclrg.gif` and `LIVElrg.gif` state none. */
  private val Rating   = """/ratings/UK/([A-Za-z0-9]+?)(?:lrg|sml)?\.\w+""".r
  private val NoRating = Set("TBC", "LIVE")

  /** The page's film cards as films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    require(page.selectFirst("div.grid-cols-10 h1") != null, s"no film cards on the Admit One page $url — the template changed")
    val slots = for {
      card     <- page.select("div.grid-cols-10:has(h1)").asScala.toSeq
      title    <- Option(card.selectFirst("h1")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      day      <- card.select("div:has(> div.grid > a.btn-primary)").asScala.toSeq
      date     <- AdmitOneScheduleParser.dayOf(day.ownText, today).toSeq if ScrapeHorizon.includes(today)(date)
      button   <- day.select("> div.grid > a.btn-primary[href]").asScala.toSeq
      start    <- ScrapeClock.atClock(date, button.text).toSeq
    } yield AdmitOneSlot(title, card, Showtime(dateTime = start, bookingUrl = Some(button.attr("abs:href")), format = formats(button)))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.head.card, showtimes, cinema))
  }

  private def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = Runtime.findFirstMatchIn(card.text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst("img[src]")).map(_.attr("abs:src")).filter(src => src.nonEmpty && !src.contains("/ratings/")),
      filmUrl   = Option(card.selectFirst("h1 a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(card.selectFirst("img[src*=/ratings/]")).flatMap(img => Rating.findFirstMatchIn(img.attr("src"))).map(_.group(1))
        .filterNot(certificate => NoRating.contains(certificate.toUpperCase(Locale.ROOT))).flatMap(AgeRating.normalize)
    )

  /** A screening's tags, from the icon beside its time ("Subtitled icon"); the venue's other strands (a studio screening, a bar event, parent and
   *  baby) are no format `ScreeningTokens` keeps. */
  private def formats(button: Element): List[String] =
    if (button.select("img[alt]").asScala.exists(_.attr("alt").startsWith("Subtitled"))) List("Subtitled") else Nil
}
