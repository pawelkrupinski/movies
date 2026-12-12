package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.math.Ordering.Implicits.infixOrderingOps

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.{ListingLedger, ListingPages, ScrapeClock, ScrapeDates, ScrapeImages, ScrapeRuntime}
import services.cinemas.common.{ListingFacts, ScraperParse}
import tools.{HttpFetch, HttpRead}

/**
 * Kino Tatry — the independent repertory cinema at ul. Sienkiewicza 40 in Łódź.
 * Filmweb stopped carrying its (sparse) programme, so it's scraped straight from
 * the venue's own WordPress site (`kinotatrylodz.pl`, the `ergotree` theme).
 *
 * The whole currently-scheduled slate lives inline on the HOMEPAGE ("START |
 * REPERTUAR KINA"): a carousel of cards, each an `h3.title-article` title, a
 * `ul.harmonogram-list` of `<li><strong>DD/MM/YYYY:</strong> HH:MM</li>` slots
 * (a `li` may carry several comma-separated times), an `a.btn-theme` link to the
 * film's `/repertuar/<slug>/` detail page, and an `img.wp-post-image` poster.
 *
 * The homepage is curated by the cinema to its current programme and drops a
 * card once its screenings pass, so reading it directly is both complete and
 * up-to-date. (The earlier design walked the `/repertuar/` archive newest-first,
 * assuming the newest posts were the scheduled ones — but the venue re-publishes
 * old film posts when it re-screens them, so the archive's newest entries are
 * NOT the current slate; every listed film aged out and the scrape went empty.)
 * Per-card showtimes are still filtered to `>= today`, so a straggler whose only
 * date is in the past yields no showtimes and is dropped.
 *
 * The homepage card has no release year, but this is a repertory cinema showing
 * classics (Pianista 2002, Possession 1981, Basic Instinct 1992) where the year
 * is the disambiguator that stops TMDB matching a same-titled remake — so each
 * listed film's `/repertuar/<slug>/` detail page (a handful, fetched in
 * parallel) is read for its `Premiera</strong>YYYY` line.
 */
class KinoTatryClient(
  http:             HttpFetch,
  override val cinema: Cinema,
  today:            => LocalDate
) extends SingleSiteScraper {

  import KinoTatryClient._

  protected def siteUrl: String = HomepageUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    // The homepage IS the listing: a failed fetch fails the scrape (red), not an empty one.
    val cards = parseHomepage(HttpRead.page(http, HomepageUrl), today, cinema)
    // A detail page only adds facts: one that fails drops no film.
    val details = ListingPages.readEnrichment("kino-tatry-detail", cards.flatMap(_.filmUrl).distinct, identity, timeout = 1.minute) { url =>
      detailFacts(HttpRead.page(http, url))
    }
    withDetails(cards, details.flatMap((url, attempt) => attempt.toOption.map(url -> _)).toMap)
  }

  /** The homepage's `cards`, each with the facts its detail page states. */
  private def withDetails(cards: Seq[CinemaMovie], factsByUrl: Map[String, ListingFacts]): Seq[CinemaMovie] =
    cards.map { card =>
      card.filmUrl.flatMap(factsByUrl.get).fold(card)(facts => facts.onto(card.copy(movie = facts.movie(card.movie.title))))
    }
}

object KinoTatryClient {

  val BaseUrl     = "https://kinotatrylodz.pl"
  val HomepageUrl = s"$BaseUrl/"

  private val TimePat    = raw"""(${ScrapeClock.ClockText})""".r
  private val YearPat    = """(\d{4})""".r

  /** The release year mined from a `/repertuar/<slug>/` detail page's
   *  `Premiera</strong>YYYY` line, if present. */
  /** The film page's facts: its `<li><strong>label</strong>value</li>` rows (genres, "Premiera" year, running time,
    * director, countries), the age circle and the first paragraph of the description. */
  private[cinemas] def detailFacts(html: String): ListingFacts = {
    val page = Jsoup.parse(html, BaseUrl)
    def row(label: String): Option[String] =
      page.select("li:has(> strong)").asScala.find(_.selectFirst("strong").text.trim == label)
        .map(li => li.text.stripPrefix(label).trim).filter(_.nonEmpty)
    ListingFacts(
      directors = row("Reżyseria").toSeq.flatMap(ScraperParse.commaItems),
      countries = row("Produkcja").toSeq.flatMap(ScraperParse.commaItems),
      year      = row("Premiera").flatMap(YearPat.findFirstMatchIn).map(_.group(1).toInt),
      runtime   = row("Czas trwania").flatMap(ScrapeRuntime.hoursMinutesRuntime),
      genres    = ScraperParse.genreNames(row("Gatunek").toSeq.flatMap(ScraperParse.commaItems)),
      ageRating = Option(page.selectFirst("div.circle")).map(_.text.trim).filter(_.matches("""\d{1,2}\+""")),
      synopsis  = Option(page.selectFirst("div.content > p")).map(_.text.trim).filter(_.length > 20)
    )
  }

  private[cinemas] def parseHomepage(html: String, today: LocalDate, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)
    document.select("h3.title-article").asScala.toSeq.flatMap { heading =>
      val title = heading.text.trim
      Option(heading.parent()).filter(_ => title.nonEmpty).flatMap { card =>
        val showtimes = card.select("ul.harmonogram-list li").asScala.toSeq
          .flatMap(slotTimes(_, today))
          .distinct
          .sortBy(_.dateTime)
        if (showtimes.isEmpty) None
        else Some(CinemaMovie(
          movie       = Movie(title),
          cinema      = cinema,
          posterUrl   = Option(card.selectFirst("img.wp-post-image")).flatMap(ScrapeImages.largestImageUrl),
          filmUrl     = Option(card.selectFirst("a.btn-theme[href]")).map(_.absUrl("href")).filter(_.nonEmpty),
          showtimes   = showtimes
        ))
      }
    }.sortBy(_.movie.title)
  }

  /** One `harmonogram-list` `<li>` → its future-dated `Showtime`s. The `<strong>`
   *  holds `DD/MM/YYYY:`; the remaining text holds one or more `HH:MM` times. */
  private def slotTimes(li: Element, today: LocalDate): Seq[Showtime] = {
    val date = Option(li.selectFirst("strong")).map(_.text)
      .flatMap(ScrapeDates.parseDate)
      .filter(_ >= today)
    date.toSeq.flatMap { d =>
      TimePat.findAllMatchIn(li.ownText).flatMap(m => ScrapeClock.parseHHmm(m.group(1)))
        .map(t => Showtime(LocalDateTime.of(d, t), bookingUrl = None)).toSeq
    }
  }
}
