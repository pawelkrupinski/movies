package services.cinemas.pl

import java.time.LocalDateTime
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.SynopsisProse
import services.titles.FormatTags
import services.cinemas.common.{SingleSiteScraper, ListingPages}
import tools.{HttpFetch, HttpRead}
import services.cinemas.common.ScrapeRuntime
import tools.RegexText.rx

/**
 * Służewski Dom Kultury cinema (Warszawa). The Joomla "kino" category page is
 * paged via `?start=N`; each item carries the screening's title, absolute
 * date+time and poster, linking to an event page with the auditorium, biletyna
 * booking link, director / countries / year / runtime and synopsis.
 */
class SdkClient(http: HttpFetch) extends SingleSiteScraper {

  val cinema: Cinema = SluzewskiDomKultury

  private val BaseUrl    = "https://sdk.waw.pl"
  private val ListingUrl = s"$BaseUrl/wydarzenia/rodzaj-wydarzenia/kino"
  private val PageSize   = 11
  private val MaxStart   = 200
  private val DateTimePat = rx"""(\d{2}\.\d{2}\.\d{4})\s*/\s*\S+\s*/\s*${ScrapeClock.ClockPartsDotted}"""

  private case class Item(title: String, dateTime: LocalDateTime, detailUrl: String, poster: Option[String])

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val items = listingItems()

    val details = ListingPages.readMore("sdk-details", items.map(_.detailUrl).distinct, identity[String], timeout = ListingPages.SlowPageTimeout) { url =>
      Option(HttpRead.page(http, url)).map(Jsoup.parse)
    }.toMap

    def showtimeOf(item: Item) = {
      val page = details.getOrElse(item.detailUrl, None)
      Showtime(item.dateTime, page.flatMap(booking), page.flatMap(room), page.toList.flatMap(versionOf))
    }
    SlotsToMovies.fold(items, _.title, showtimeOf, order = SlotsToMovies.MovieOrder.asGrouped) { (title, group, showtimes) =>
      val primary = group.first
      val d       = details.getOrElse(primary.detailUrl, None)
      CinemaMovie(
        movie     = Movie(title = title, runtimeMinutes = d.flatMap(metaLi(_, "czas trwania").flatMap(ScrapeRuntime.firstNumberIn)),
                          releaseYear = d.flatMap(metaLi(_, "rok produkcji").flatMap(yearIn)),
                          countries = d.toSeq.flatMap(metaLi(_, "kraj produkcji").toSeq.flatMap(ScraperParse.commaItems)),
                          genres = ScraperParse.genreNames(d.toSeq.flatMap(metaLi(_, "gatunek").toSeq.flatMap(ScraperParse.commaItems)))),
        cinema    = cinema,
        posterUrl = primary.poster,
        filmUrl   = Some(primary.detailUrl),
        synopsis  = d.flatMap(x => Option(x.selectFirst("div.item-fulltext")).orElse(Option(x.selectFirst("div.com-content-article__body"))))
                      .map(SynopsisProse.blockText(_).trim).filter(_.length > 20),
        director  = d.toSeq.flatMap(metaLi(_, "reżyseria").toSeq.flatMap(ScraperParse.commaItems)),
        cast      = d.toSeq.flatMap(metaLi(_, "występują").toSeq.flatMap(ScraperParse.commaItems)),
        ageRating = d.flatMap(ageOf),
        showtimes = showtimes
      )
    }
  }

  /** The listing's items, `?start=` page after page ([[ListingPages.walk]]) until [[moreItems]] ends it. */
  private def listingItems()(using ListingLedger): Seq[Item] =
    ListingPages.walk(page => parseListPage(HttpRead.page(http, s"$ListingUrl?start=${(page - 1) * PageSize}")))(moreItems).flatten

  /** Does another listing page follow `pages`: the last one was full, and the next one's offset is within the
   *  listing's first 200 items. */
  private def moreItems(pages: Seq[Seq[Item]]): Boolean =
    pages.lastOption.exists(_.size >= PageSize) && pages.size * PageSize <= MaxStart

  private def parseListPage(html: String): Seq[Item] =
    for
      element <- Jsoup.parse(html).select("div.item-content").asScala.toSeq
      a       <- Option(element.selectFirst("a[href*=/wydarzenia/rodzaj-wydarzenia/kino/]"))
      title   <- Some(a.attr("title").trim.replaceFirst("(?i)\\s*/\\s*(kino|film|z cyklu).*$", "").replaceAll("[„”\"“]", "").trim)
                   .filter(_.nonEmpty)
      m       <- DateTimePat.findFirstMatchIn(element.text)
      day     <- ScrapeDates.parseDate(m.group(1).nn) // `.nn`: the group is mandatory
      time    <- ScrapeClock.clockAt(m, 2)
    yield {
      val poster = Option(element.selectFirst("figure.item-image img[src]")).flatMap(ScrapeImages.largestImageSource)
        .map(ScraperParse.onSite(BaseUrl))
      Item(title, day.atTime(time), ScraperParse.onSite(BaseUrl)(a.attr("href")), poster)
    }

  private def booking(document: org.jsoup.nodes.Document): Option[String] =
    Option(document.selectFirst("a[href*=biletyna]")).map(_.attr("href")).filter(_.nonEmpty)

  private def room(document: org.jsoup.nodes.Document): Option[String] =
    document.select("dl.event-details dd").asScala.find(element => Option(element.selectFirst("span.text-muted")).isDefined)
      .flatMap(d => Option(d.selectFirst("span.text-muted"))).map(_.text.trim).filter(_.nonEmpty)

  /** "Wersja językowa: polski dubbing" → DUB (a page's one language line bills its screening). */
  private def versionOf(document: org.jsoup.nodes.Document): List[String] =
    metaLi(document, "wersja językowa").toList.flatMap(v => FormatTags.formatTokensIn(v.toLowerCase(Locale.ROOT))).distinct

  /** The "Wiek:" detail's value when it is a number ("18+"); "Dorośli" states none. */
  private def ageOf(document: org.jsoup.nodes.Document): Option[String] =
    document.select("dd span.text-muted").asScala.find(_.text.trim.startsWith("Wiek"))
      .flatMap(label => Option(label.nextElementSibling)).map(_.text.trim)
      .filter(_.matches("""\d{1,2}\+"""))

  private def metaLi(document: org.jsoup.nodes.Document, label: String): Option[String] =
    document.select("li").asScala.find(_.text.toLowerCase(Locale.ROOT).startsWith(label))
      .map(_.text.replaceFirst(s"(?i)^$label[:\\s]*", "").trim).filter(_.nonEmpty)

  private def yearIn(s: String): Option[Int] = """(\d{4})""".r.findFirstMatchIn(s).map(_.group(1).nn.toInt) // `.nn`: the group is mandatory
}
