package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, DocumentDetails, FilmDetail, ListingFacts, ListingPageScraper, ScrapeClock, ScrapeDates, ScrapedSlot, ScraperParse, SlotsToMovies, SynopsisProse}
import services.titles.FormatTags
import tools.HttpFetch

/**
 * The cinema of the Kozienicki Dom Kultury, read off its own site, www.kinokozienice.pl. Its `Repertuar` page is the whole
 * advance programme: a `div.repertuardata` per day ("30 grudnia - Środa", no year) and under it a table per screening with
 *   - `span.godzina`, the start time, and `a.kupbilet`, the ticket portal's page of that day;
 *   - `a.tytul`, the title, linking the film's own page (`index.php?dz=film&id=N`);
 *   - `span.repertuarbox` badges: the version ("2D", "dubbing", "napisy"), the minimum age ("10+"), sometimes "premiera";
 *   - a line of facts, "126', USA, 2026, Przygodowy, Familijny": minutes, countries, production year, genres.
 *
 * The film's page adds the director, cast, synopsis, poster and trailer, read as the deferred detail. The site states no
 * original title and no external id.
 *
 * The site answers only under its `www.` name: plain `http://` redirects to a doubled `www.www.` host.
 */
class KinoKozieniceClient(protected val http: HttpFetch, override val cinema: Cinema, today: => LocalDate)
    extends ListingPageScraper(http, KinoKozieniceClient.RepertoireUrl, KinoKozieniceClient.RepertoireUrl) with DocumentDetails {

  override val detailGroup: String = "kino-kozienice"

  protected def parsePage(html: String): Seq[CinemaMovie] = KinoKozieniceClient.parse(html, cinema, today)

  protected def detailParser: Document => FilmDetail = KinoKozieniceClient.parseDetail
}

object KinoKozieniceClient {

  val RepertoireUrl = "https://www.kinokozienice.pl/index.php?dz=repertuar"

  private val Minutes = """(\d+)\s*['’]""".r

  /** The programme; a page without the site's own "Repertuar" heading is no programme and fails the scrape. */
  private def parse(html: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, RepertoireUrl)
    require(document.select("div.naglowek").asScala.exists(_.text.trim == "Repertuar"), s"$RepertoireUrl has no programme heading: the site changed")
    val slots = ScrapeDates.underDayHeaders(document.select("div.repertuardata, table:has(> tbody > tr > td > span.godzina)").asScala) {
      case day if day.hasClass("repertuardata") => ScrapeDates.parseDayMonth(day.text).flatMap(ScrapeDates.upcomingDate(_, today))
    }(slotOf)
    SlotsToMovies.basic(slots, cinema)
  }

  private def slotOf(screening: Element, date: LocalDate): Option[ScrapedSlot] =
    for
      film  <- Option(screening.selectFirst("a.tytul"))
      title  = film.text.trim if title.nonEmpty
      time  <- Option(screening.selectFirst("span.godzina")).flatMap(element => ScrapeClock.parseHHmm(element.text))
    yield {
      val badges = screening.select("span.repertuarbox").asScala.toSeq.map(_.text.trim)
      ScrapedSlot(
        title      = title,
        dateTime   = LocalDateTime.of(date, time),
        bookingUrl = Option(screening.selectFirst("a.kupbilet")).map(_.attr("abs:href")).filter(_.nonEmpty),
        filmUrl    = Some(film.attr("abs:href")).filter(_.nonEmpty),
        format     = FormatTags.formatTokensIn(badges.mkString(" ")),
        facts      = Option(screening.selectFirst("span.dopisek > div")).fold(ListingFacts())(line => factsOf(line.text))
                       .copy(ageRating = badges.filter(_.endsWith("+")).flatMap(AgeRating.normalize).headOption)
      )
    }

  /** "103', Japonia, USA, 2003, Komedia, Dramat": what stands before the year is the running time and the countries, what
   *  follows it the genres. A line with no year cannot tell a country from a genre, so it states its minutes only. */
  private def factsOf(line: String): ListingFacts = {
    val (beforeYear, fromYear) = ScraperParse.commaItems(line).span(item => !ScraperParse.YearToken.matches(item))
    val (minutes, countries)   = beforeYear.partition(Minutes.matches)
    val runtime = minutes.headOption.flatMap(item => Minutes.findFirstMatchIn(item)).flatMap(_.group(1).nn.toIntOption).filter(_ > 0) // `.nn`: the group is mandatory
    fromYear match {
      case year +: genres => ListingFacts(runtime = runtime, countries = countries, year = year.toIntOption, genres = genres)
      case _              => ListingFacts(runtime = runtime)
    }
  }

  /** A film's page: its credits are the rows of `table.filmfont`, a bold label ("Reżyseria:") and its names. */
  private def parseDetail(page: Document): FilmDetail = {
    val credits = page.select("table.filmfont tr").asScala.flatMap { row =>
      Option(row.selectFirst("td b")).zip(Option(row.selectFirst("td:last-child")))
        .map { case (label, names) => label.text.trim.stripSuffix(":").toLowerCase(Locale.ROOT) -> names.text }
    }.toMap
    FilmDetail(
      synopsis   = Option(page.selectFirst("div.filmopis")).map(SynopsisProse.cleanSynopsis(_)).filter(_.nonEmpty),
      director   = ScraperParse.labelledItems(credits, "reżyseria"),
      cast       = ScraperParse.labelledItems(credits, "obsada"),
      posterUrl  = Option(page.selectFirst("img[src^=plakaty/]")).map(_.attr("abs:src")),
      trailerUrl = Option(page.selectFirst("iframe[src*=youtube]")).flatMap(frame => ScraperParse.youTubeWatchUrl(frame.attr("abs:src")))
    )
  }
}
