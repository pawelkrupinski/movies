package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{ListingFacts, ListingLedger, ListingPages, ScrapeClock, ScraperParse, SynopsisProse}
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * Kino Jedność (Sędziszów Małopolski). WordPress site with a two-level layout:
 * the listing at `www.kinosedziszow.pl/repertuar-2/` gives one
 * `div.item-repertoire` per film (title + a link to a detail page, but only a
 * marketing "Od 12 czerwca" date range — no times). The discrete dated
 * screenings live on each film's detail page (`/repertuar/<slug>/`) under a
 * `div.available-item` per slot: `span.date` ("YYYY-MM-DD"), `span.time`
 * ("HH:MM") and a `kino.mgoks.pl` booking link. So we fetch the listing, then
 * each detail page in parallel.
 *
 * (The bare `kinosedziszow.pl` host returns nothing — the `www.` host is
 * authoritative.) Previously scraped from Filmweb, which had silently gone
 * empty for the venue.
 */
class KinoJednoscClient(http: HttpFetch, override val cinema: Cinema = KinoJednosc)
    extends SingleSiteScraper {

  import KinoJednoscClient._

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val films = parseListing(HttpRead.page(http, ListingUrl))
    val urls  = films.map(_._2).distinct

    val byUrl = ListingPages.readMore("kino-jednosc", urls, identity[String], timeout = 1.minute) { url =>
      Option(HttpRead.page(http, url)).map(parseFilmPage)
    }.toMap

    SlotsToMovies.foldBlocks(films, _._1, (film: (String, String)) => byUrl.get(film._2).flatten.fold(Seq.empty)(_.showtimes)) { (title, group, showtimes) =>
      val facts = group.flatMap(film => byUrl.get(film._2).flatten).headOption.map(_.facts).getOrElse(ListingFacts())
      Some(facts.onto(CinemaMovie(
        movie     = facts.movie(title),
        cinema    = cinema,
        filmUrl   = group.headOption.map(_._2),
        showtimes = showtimes
      )))
    }
  }
}

object KinoJednoscClient {

  val BaseUrl     = "https://www.kinosedziszow.pl"
  val ListingUrl  = s"$BaseUrl/repertuar-2/"

  /** (title, detail-page URL) for each film tile on the listing. */
  private[cinemas] def parseListing(html: String): Seq[(String, String)] =
    Jsoup.parse(html, BaseUrl).select("div.item-repertoire").asScala.toSeq.flatMap { item =>
      for {
        title <- Option(item.selectFirst("h2.title-repertoire")).map(_.text.trim).filter(_.nonEmpty)
        url   <- Option(item.selectFirst("a.wrap-entry-repertoire")).map(_.attr("abs:href")).filter(_.nonEmpty)
      } yield (title, url)
    }

  /** Discrete showtimes off a film detail page. Each `div.available-item`
   *  repeats its date/time inside a `.on-hover` block, so take the first
   *  `span.date`/`span.time` (document order = the outer pair). */
  /** One film page: its screenings and the facts its info rows ("Gatunek", "Produkcja", "Od lat", "Czas trwania"), its
    * description and its trailer modal state. */
  private[cinemas] case class FilmPage(facts: ListingFacts, showtimes: Seq[Showtime])

  private[cinemas] def parseFilmPage(html: String): FilmPage = {
    val page = Jsoup.parse(html, BaseUrl)
    FilmPage(factsOf(page), showtimesOf(page))
  }

  private def infoRow(page: Document, label: String): Option[String] =
    page.select("div.wrap-info").asScala.find(_.select("> b").text.trim.stripSuffix(":").trim == label)
      .map(row => row.text.stripPrefix(row.select("> b").text).trim).filter(_.nonEmpty)

  private def factsOf(page: Document): ListingFacts =
    ListingFacts(
      genres     = infoRow(page, "Gatunek").toSeq.flatMap(ScraperParse.listItems),
      countries  = infoRow(page, "Produkcja").toSeq.flatMap(ScraperParse.commaItems),
      ageRating  = infoRow(page, "Od lat").flatMap(_.toIntOption).map(age => s"$age+"),   // "b.o." states none
      runtime    = infoRow(page, "Czas trwania").flatMap(_.toIntOption),
      synopsis   = Option(page.selectFirst("div.wrap-info:has(> p)")).map(SynopsisProse.blockText(_).trim).filter(_.length > 20),
      trailerUrl = Option(page.selectFirst("div.reveal iframe[data-litespeed-src], div.reveal iframe[src^=http]"))
                     .flatMap(frame => ScraperParse.canonicalTrailer(Option(frame.attr("data-litespeed-src")).filter(_.nonEmpty).getOrElse(frame.attr("src"))))
    )

  private def showtimesOf(page: Document): Seq[Showtime] =
    page.select("div.available-item").asScala.toSeq.flatMap { item =>
      for {
        date <- Option(item.selectFirst("span.date")).map(_.text.trim).flatMap(d => TimeValue.of(LocalDate.parse(d)))
        time <- Option(item.selectFirst("span.time")).map(_.text.trim).flatMap(ScrapeClock.parseHHmm)
      } yield {
        val booking = Option(item.selectFirst("a.button-success")).map(_.attr("abs:href")).filter(_.nonEmpty)
        Showtime(LocalDateTime.of(date, time), booking)
      }
    }
}
