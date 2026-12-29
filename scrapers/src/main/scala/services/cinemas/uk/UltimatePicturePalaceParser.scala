package services.cinemas.uk

import java.time.LocalDate
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, ScrapeImages, ScraperParse}
import UkText.*

/**
 * Pure reader of the Ultimate Picture Palace's own site (`uppcinema.com`, Oxford), captured 2026-12-06:
 *
 *  - the what's-on page's "By date" tab (`div.et_pb_tab_1`): a `div.oneDay` for each day on sale, its heading a printed day ("Tomorrow
 *    (Monday 7th December)") and a `div.oneshow` for each screening: its time (`24h`), the film's page, the title (cut short at 32
 *    characters) with the certificate in `span.certificate` ("Cert-TBC" for none yet), the venue's note ("Descriptive Subtitles",
 *    "£6 for Members", "+ Introduction") and the Savoy booking link;
 *  - a film's show page: the whole title (`h2.entry-title`), the credits line `Directed by A & B | USA/UK | 2026 | 1h 59m | [language |]
 *    [Starring C, D]`, the synopsis paragraphs after it, the trailer's YouTube embed and the poster as `og:image`.
 *
 * The site states no genres. A surprise screening has no credits line.
 */
object UltimatePicturePalaceParser {

  /** A film of the "By date" tab: its page, the certificate the list gives and every screening. */
  case class Listed(page: String, certificate: Option[String], showtimes: Seq[Showtime])

  private val Directed = """(?i)^directed by\s+(.+)$""".r
  private val Starring = """(?i)^starring\s+(.+)$""".r
  private val Year     = """(?:18|19|20)\d{2}""".r
  private val Duration = """(?:\d+\s*h)?\s*(?:\d+\s*m)?""".r

  /** The films of the tab with a screening from `today` on, in the order each first appears. */
  def listed(whatsOn: String, base: String, today: LocalDate): Seq[Listed] = {
    val days = Jsoup.parse(whatsOn, base + "/").select("div.et_pb_tab_1 div.oneDay").asScala.toSeq
    require(days.nonEmpty, "the UPP's what's-on page has no 'By date' tab — the site changed")
    val screenings = for
      day  <- days
      date <- UkPrintedDay.Pattern.findFirstMatchIn(day.select("div.dayName h5").text).flatMap(UkPrintedDay.date(_, today)).toSeq if ScrapeHorizon.includes(today)(date)
      show <- day.select("div.oneshow").asScala.toSeq
      page <- Option(show.selectFirst("div.oneshowdetails a[href*=/show/]")).map(_.attr("abs:href")).toSeq
      time <- ScrapeClock.parseHHmm(show.select("div.oneshowtime").text).toSeq
    yield (page, Option(show.selectFirst("span.certificate")).map(_.text.trim).flatMap(AgeRating.normalize), Showtime(
      dateTime   = date.atTime(time),
      bookingUrl = Option(show.selectFirst("a[href*=savoysystems]")).map(_.attr("abs:href")),
      format     = if show.select("div.shownotes").text.toLowerCase(Locale.ROOT).contains("subtitles") then List("Subtitled") else Nil))
    screenings.map(_._1).distinct.map { page =>
      val own = screenings.filter(_._1 == page)
      Listed(page, own.flatMap(_._2).headOption, own.map(_._3))
    }
  }

  /** The film with its show page's title, credits, synopsis, trailer and poster. */
  def film(listed: Listed, pageHtml: String, cinema: Cinema): CinemaMovie = {
    val page    = Jsoup.parse(pageHtml, listed.page)
    val details = Option(page.selectFirst("div.show-details-text:has(strong)"))
    val credits = details.map(_.text.plain).toSeq.flatMap(_.split("\\s*\\|\\s*").toSeq).filter(_.nonEmpty)
    CinemaMovie(
      movie      = Movie(
        title          = Option(page.selectFirst("h2.entry-title")).map(_.ownText.plain).filter(_.nonEmpty).getOrElse(listed.page),
        runtimeMinutes = credits.find(segment => segment.nonEmpty && Duration.matches(segment)).flatMap(_.hoursAndMinutes),
        releaseYear    = credits.find(Year.matches).map(_.toInt),
        countries      = credits.drop(1).headOption.filterNot(segment => Year.matches(segment) || Starring.matches(segment)).toSeq.flatMap(ScraperParse.listItems)),
      cinema     = cinema,
      posterUrl  = ScrapeImages.printedOgImage(page),
      filmUrl    = Some(listed.page),
      synopsis   = details.flatMap(synopsis),
      cast       = credits.collectFirst { case Starring(names) => ScraperParse.creditItems(names.nn) }.getOrElse(Nil), // `.nn`: the bound group is mandatory
      director   = credits.collectFirst { case Directed(names) => ScraperParse.listItems(names.nn) }.getOrElse(Nil), // `.nn`: the bound group is mandatory
      showtimes  = listed.showtimes,
      trailerUrl = page.select("iframe[src]").asScala.map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer(_)).headOption,
      ageRating  = listed.certificate.orElse(Option(page.selectFirst("h2.entry-title span.cert")).map(_.text.trim).flatMap(AgeRating.normalize)))
  }

  /** The film's own words: the paragraphs right after the credits line, before the next module (the category buttons, the trailer). */
  private def synopsis(details: Element): Option[String] =
    Some(details.parent.children.asScala.dropWhile(_ ne details).drop(1).takeWhile(_.tagName == "p").map(_.text.plain).filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty)
}
