package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*
import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse, WixEventsClientFrozen}
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of Chiddingfold Village Hall Cinema's Wix site (`chiddingfoldcinema.com`, captured 2026-12-06), one film a month on
 * a Friday:
 *
 *  - the home page's "What's On" repeater: a card for each film with its title, "Buy Tickets" link (the film's Wix event page), genres,
 *    certificate, running time ("1hr 40 mins"), an IMDb link and the synopsis, which ends "Starring A, B & C.". The card also types a day
 *    and a time; they are typed by hand and the 9:00 pm of a film that starts at 20:00 shows they cannot be trusted, so they are not read;
 *  - the event page's `wix-warmup-data`: the screening's start (a UTC instant, read in the venue's zone), the title and the poster.
 *
 * The IMDb link is not carried (the model keeps no venue-given IMDb id). No director, year or country is offered.
 */
object ChiddingfoldCinemaParserFrozen {

  /** One film card of the home page: what it says of the film and the Wix event page that holds its day. */
  final case class Card(title: String, eventUrl: String, genres: Seq[String], certificate: Option[String], runtimeMinutes: Option[Int], synopsis: Option[String])

  private val Certificate = """(?i)^(U|PG|12A?|15|18)$""".r
  private val Starring    = """(?is)\bStarring\s+(.+?)\.?\s*$""".r

  /** The home page's film cards. A page with none is a broken page, not an empty programme: it throws. */
  def cards(home: String, origin: String): Seq[Card] = {
    val cards = Jsoup.parse(home, origin + "/").select("[role=listitem]").asScala.toSeq.flatMap(card)
    require(cards.nonEmpty, "Chiddingfold's home page has no film cards: the site changed")
    cards
  }

  private def card(item: Element): Option[Card] = {
    val paragraphs = item.select("p").asScala.map(_.text.plain).filter(_.nonEmpty).toSeq
    for {
      title <- Option(item.selectFirst("h2")).map(_.text.plain).filter(_.nonEmpty)
      link  <- Option(item.selectFirst("a[href*=/events/]")).map(_.absUrl("href")).filter(_.nonEmpty)
    } yield Card(
      title          = title,
      eventUrl       = link,
      genres         = Option(item.selectFirst("h5")).toSeq.flatMap(h => ScraperParse.commaItems(h.text.plain)),
      certificate    = paragraphs.collectFirst { case Certificate(rating) => rating }.flatMap(AgeRating.normalize),
      runtimeMinutes = paragraphs.find(_.matches("""(?i)^\d+\s*(?:h|hr|hrs|hour|hours|min|mins)\b.*""")).flatMap(_.hoursAndMinutes),
      synopsis       = paragraphs.filter(_.length > 40).maxByOption(_.length))
  }

  /** The film of a card, its screening read off its event page; none when the screening is not from `today` on or the page names no start. */
  def film(card: Card, eventPage: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val event = eventOf(eventPage)
    for {
      when <- WixEventsClientFrozen.startOf(event, TimeZones.UnitedKingdom)
      if ScrapeHorizon.includes(today)(when.toLocalDate)
    } yield CinemaMovie(
      movie     = Movie(title = card.title, runtimeMinutes = card.runtimeMinutes, genres = card.genres),
      cinema    = cinema,
      posterUrl = jsonText(event \ "mainImage" \ "url"),
      filmUrl   = Some(card.eventUrl),
      synopsis  = card.synopsis.orElse(jsonText(event \ "description")),
      cast      = card.synopsis.flatMap(text => Starring.findFirstMatchIn(text)).toSeq.flatMap(m => ScraperParse.listItems(m.group(1).replaceAll("""\s+and\s+""", ", "))),
      showtimes = Seq(Showtime(when, Some(card.eventUrl), None, Nil)),
      ageRating = card.certificate)
  }

  /** The event an event page's warmup data holds. A page without it is a broken page: it throws. */
  private def eventOf(page: String): JsValue =
    (Json.parse(WixEventsClientFrozen.warmupData(page)) \\ "event").find(event => (event \ "scheduling").isDefined)
      .getOrElse(throw new IllegalStateException("no Wix event on the page: the site changed"))
}
