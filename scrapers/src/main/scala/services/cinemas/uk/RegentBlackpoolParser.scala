package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeHorizon, SlotsToMovies}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of The Regent Blackpool's cinema page (a Squarespace page, captured 2026-12-06): a card for each film it sells, with the
 * film's title, the day ("Friday - 11th December 2026", the weekday and the date with a dash between), the time ("7.00pm doors open
 * (7.30pm film starts)", or "EARLIER SHOWING - 6pm"), a synopsis and a "Book Now" link to the venue's TicketSource page. The page's
 * other cards (the meal deals, the advertising) have no booking link and are not films. A card is a single screening. Between
 * programmes the venue takes the film cards down and leaves the others (2026-12-28, the day after its last film): an empty
 * programme, while a page with no card of any kind is one this parser no longer reads, and fails the scrape.
 *
 * The TicketSource link carries a date and time too, but not always the card's (Christmas Vacation's says the 19th, its card the
 * Friday the 18th; Paddington's, 7.30pm, its card an earlier 6pm), so the printed day and time are the screening and the link is
 * only the booking page. The synopsis is Wikipedia's lead where the venue copied it, so it names the production year, the director
 * and the star ("Elf is a 2003 American Christmas comedy film directed by Jon Favreau ... It stars Will Ferrell"), which are read from it.
 * The card's picture is a "Tonight" banner, not the poster, and is not carried.
 */
object RegentBlackpoolParser {

  private val FilmStarts = """(?i)\b(\d{1,2})(?:[.:](\d{2}))?\s*([ap])m\s*film starts""".r
  private val Dash       = """^([A-Za-z]+)\s*-\s*""".r
  private val Person     = """[A-Z][\p{L}.'’-]+(?: [A-Z][\p{L}.'’-]+)+"""
  private val Director   = s"""directed by ($Person?)(?= and\\b|,|\\.|\\s+written|$$)""".r
  private val Star       = s"""\\bstars ($Person?)(?= as\\b|,|\\.| and\\b|$$)""".r
  private val Year       = """(?i)\b(?:is|was) an? ((?:19|20)\d\d) [^.]*?\bfilm\b""".r

  private final case class Slot(title: String, dateTime: LocalDateTime, booking: String, card: Element)

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val cards = Jsoup.parse(html, base + "/").select("figure:has(.image-title)").asScala.toSeq
    require(cards.nonEmpty, s"$base/cinema has no cards at all: the site changed")
    val slots = cards.flatMap(slotOf(_, today)).filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate))
    SlotsToMovies.fold(slots, _.title, slot => Showtime(slot.dateTime, Some(slot.booking), None, Nil))((title, group, showtimes) => filmOf(title, group.first.card, cinema, showtimes))
  }

  private def paragraphs(card: Element): Seq[String] =
    card.select(".image-subtitle p").asScala.toSeq.map(_.text.plain).filter(_.nonEmpty)

  private def slotOf(card: Element, today: LocalDate): Option[Slot] = {
    val lines = paragraphs(card)
    for
      title   <- Option(card.selectFirst(".image-title")).map(_.text.plain).filter(_.nonEmpty)
      booking <- Option(card.selectFirst("a[href*=ticketsource.com]")).map(_.attr("abs:href"))
      day     <- lines.headOption.flatMap(line => UkPrintedDay.Pattern.findFirstMatchIn(Dash.replaceFirstIn(line, "$1 ")))
      date    <- UkPrintedDay.date(day, today)
      time    <- lines.drop(1).headOption.flatMap(startOf)
    yield Slot(title, date.atTime(time), booking, card)
  }

  /** The film's start: the time before "film starts" when the line gives doors and film, else the line's first time. */
  private def startOf(line: String): Option[LocalTime] =
    UkPrintedTime.matching(FilmStarts, line).orElse(UkPrintedTime.first(line))

  private def filmOf(title: String, card: Element, cinema: Cinema, showtimes: Seq[Showtime]): CinemaMovie = {
    val synopsis = paragraphs(card).drop(2).mkString("\n\n")
    CinemaMovie(
      movie     = Movie(title = title, releaseYear = Year.findFirstMatchIn(synopsis).map(_.group(1).nn.toInt)), // `.nn`: the group is mandatory
      cinema    = cinema,
      synopsis  = Some(synopsis).filter(_.nonEmpty),
      showtimes = showtimes,
      cast      = Star.findFirstMatchIn(synopsis).map(_.group(1).nn).toSeq, // `.nn`: the group is mandatory
      director  = Director.findFirstMatchIn(synopsis).map(_.group(1).nn).toSeq) // `.nn`: the group is mandatory
  }
}
