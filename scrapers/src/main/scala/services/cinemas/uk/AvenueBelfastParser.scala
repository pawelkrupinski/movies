package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.time.format.DateTimeFormatter

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeHorizon, ScraperParse, ScrapeClock}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}
import tools.TimeValue

/**
 * Pure reading of The Avenue, Belfast's own site (theavenuecinema.com, Omniplex's boutique brand on the Admit One booking platform,
 * captured 2026-12-07). The cinema page `/cinemas/belfast` is the whole programme: a block for each film with its poster
 * (`filmimages/small/<code>.jpg`), BBFC certificate, running time ("1hr 45min"), synopsis, trailer (`showTrailer('<YouTube id>')`) and a
 * listing for each day the film plays (`data-date="07-12-2026"`), each showing a booking link, its time and a `data-at` of the picture
 * and the event type (" (2D | Seniors Club)"). The film's own page adds the director and genres ([[detail]]).
 */
object AvenueBelfastParser {

  private val DataDate = DateTimeFormatter.ofPattern("dd-MM-yyyy")
  private val Trailer  = """showTrailer\('([^']+)'\)""".r
  private val Rating   = """(?:BBFC\s*-\s*)?(U|PG|12A?|15|18|R18)\b""".r

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page     = Jsoup.parse(html, base + "/")
    val listings = page.select("div.OMP_listingSection[id^=list]").asScala.toSeq
    require(listings.nonEmpty, s"$base/cinemas/belfast has no film listings: the site changed")
    listings.flatMap(filmOf(page, _, cinema, today))
  }

  private def filmOf(page: Element, listing: Element, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val code      = listing.id.stripPrefix("list")
    val container = listing.parents.asScala.find(_.hasClass("OMP_splitContainer")).getOrElse(page)
    val showtimes = listing.select("div.OMP_listingDate").asScala.toSeq.flatMap(showingsOf(_, today)).distinct.sortBy(_.dateTime)
    for
      link  <- Option(container.selectFirst(s"a[a1-data-eventCode=$code]"))
      title <- Option(link.selectFirst("h3.eventFilmTitle")).map(_.text.plain).filter(_.nonEmpty) if showtimes.nonEmpty
    yield CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = Option(container.selectFirst(".OMP_ratingRunningSection p.OMP_colourD")).flatMap(_.text.hoursAndMinutes)),
      cinema     = cinema,
      posterUrl  = Option(container.selectFirst(s"img[src*=filmimages/small/$code.jpg]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(link.attr("abs:href")).filter(_.nonEmpty),
      synopsis   = Option(container.selectFirst(s"#description$code p.eventSynopsis")).map(_.text.plain).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = container.select("[onclick*=showTrailer]").asScala.flatMap(el => Trailer.findFirstMatchIn(el.attr("onclick"))).headOption
        .flatMap(id => ScraperParse.canonicalTrailer(s"https://www.youtube.com/watch?v=${id.group(1)}")),
      ageRating  = container.select(".OMP_ratingRunningSection img[title]").asScala.flatMap(img => Rating.findFirstMatchIn(img.attr("title"))).headOption.map(_.group(1).nn).flatMap(AgeRating.normalize)) // `.nn`: the group is mandatory
  }

  /** One day's showings: each booking link with its time, and its picture and event type as formats beyond plain "2D". */
  private def showingsOf(day: Element, today: LocalDate): Seq[Showtime] =
    TimeValue.of(LocalDate.parse(day.attr("data-date"), DataDate)).filter(ScrapeHorizon.includes(today)).toSeq.flatMap { date =>
      day.select("a.OMP_buttonSelection[href*=/booking/]").asScala.toSeq.flatMap { link =>
        ScrapeClock.isoTime(link.selectFirst("span").text.plain).map { time =>
          Showtime(LocalDateTime.of(date, time), Some(link.attr("abs:href")), None, formatsOf(link.attr("data-at")))
        }
      }
    }

  private def formatsOf(printed: String): List[String] =
    printed.replaceAll("[()]", "").split('|').toList.map(_.plain).filter(part => part.nonEmpty && part != "2D").distinct

  /** A film's own page: its director and genres, which the cinema page does not print. */
  def detail(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("div.OMP_descriptionSection h6.eventSynopsis").asScala.flatMap(h => Option(h.nextElementSibling).map(h.text.plain -> _.text.plain)).toMap
    FilmDetail(
      director = facts.get("Director").toSeq.flatMap(ScraperParse.creditItems),
      genres   = ScraperParse.labelledItems(facts, "Genres"))
  }
}
