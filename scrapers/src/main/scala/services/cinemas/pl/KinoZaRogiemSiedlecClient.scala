package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ListingLedger, ScrapeClock, ScrapeDates, ScraperParse, SingleSiteScraper}
import services.cinemas.common.{PageDetails, FilmDetail, SlotsToMovies, SynopsisProse}
import tools.{HttpFetch, HttpRead}

/**
 * Kino za Rogiem w Siedlcu (GOK Siedlec, Wielkopolska — near Wolsztyn, NOT the
 * city of Siedlce). Its repertoire at `goksiedlec.pl/kino/` is a WooCommerce
 * shop: every screening is its own WooCommerce PRODUCT (not a calendar entry),
 * one `li.product` per `ul.products` page, with WordPress's own pagination
 * (`?product-page=N`) rather than a date range — the listing simply runs
 * forward from today until the venue's last announced screening.
 *
 * Title/date/time all live in ONE product-title string, no separate fields:
 *   „<Title>”  – D <miesiąc genitive> – <weekday>, godz. HH:MM
 * e.g. „Pojedynek”  – 25 września – piątek, godz. 17:00. The title is
 * everything between the curly quotes (a nested „…” inside, as in the Andre
 * Rieu concert broadcast, is kept — there is only one closing quote, so the
 * capture runs to it); the date/time is parsed from what follows.
 *
 * No booking platform: "Zarezerwuj bilet" links to the product's own
 * `/bilet/<slug>/` page (WooCommerce cart/checkout), which doubles as the
 * `filmUrl`. The poster is served lazy-loaded — the real URL is the `<img>`'s
 * `data-src`, not its placeholder `src`.
 *
 * The product page is also the film's page: its description is the Kino za
 * Rogiem network's catalogue entry (kinozarogiem.pl terms — "Rok produkcji",
 * "Produkcja", "Reżyseria" — and a "Czas trwania (min.)" row), read as the
 * deferred detail ([[fetchFilmDetail]]). Without it a bare "Dumna królewna"
 * was the 1952 Zeman film to every catalogue; the venue's is Radek Beran's 2024 one.
 */
class KinoZaRogiemSiedlecClient(
  protected val http:             HttpFetch,
  override val cinema: Cinema = KinoZaRogiemSiedlec,
  today:            => LocalDate
) extends SingleSiteScraper with PageDetails {

  import KinoZaRogiemSiedlecClient.*

  override val detailGroup: String = "kzr-siedlec"

  protected def detailParser: String => FilmDetail = parseDetail

  protected def siteUrl: String = RepertoireUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val slots = fetchPages(http).flatMap(parsePage(_, today))
    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.bookingUrl)) { (title, group, showtimes) =>
      val head = group.first
      CinemaMovie(
        movie     = Movie(title),
        cinema    = cinema,
        posterUrl = group.flatMap(_.poster).headOption,
        filmUrl   = head.bookingUrl,
        showtimes = showtimes
      )
    }
  }
}

object KinoZaRogiemSiedlecClient {

  val BaseUrl       = "https://goksiedlec.pl"
  val RepertoireUrl = s"$BaseUrl/kino/"

  // A page beyond this is either a runaway loop or a genuinely huge programme;
  // 21 films across 2 pages is the observed size, so 15 pages (~180 products)
  // is ample headroom.
  private val MaxPages = 15

  // „<Title>” — the opening mark is U+201E ("low" double quote), the closing
  // U+201D; jsoup's `.text` already decodes the `&#8222;`/`&#8221;` entities.
  private val TitlePat = "„([^”]+)”".r

  private[cinemas] case class RawSlot(
    title:      String,
    dateTime:   LocalDateTime,
    bookingUrl: Option[String],
    poster:     Option[String]
  )

  /** Every product page from 1 until one comes back with no `li.product`
   *  entries (or [[MaxPages]] is hit). */
  private[cinemas] def fetchPages(http: HttpFetch): Seq[String] =
    Iterator.from(1).take(MaxPages)
      .map(page => HttpRead.page(http, if page == 1 then RepertoireUrl else s"$RepertoireUrl?product-page=$page"))
      .takeWhile(html => !Jsoup.parse(html, BaseUrl).select("ul.products li.product").isEmpty)
      .toList

  /** The catalogue entry in the product's description tab: its linked terms, and the running time the
   *  `taxonomy-czas_trwania` row prints bare ("80"), in minutes. */
  private[cinemas] def parseDetail(html: String): FilmDetail = {
    val description = Option(Jsoup.parse(html, BaseUrl).selectFirst("#tab-description"))
    description.fold(FilmDetail()) { root =>
      ScraperParse.kinoZaRogiemTerms(root).copy(
        runtimeMinutes = Option(root.selectFirst("div.taxonomy-czas_trwania")).flatMap(_.ownText.trim.toIntOption).filter(_ > 0),
        // "Wiek: 7" → "7+"
        ageRating      = Option(root.selectFirst("div.taxonomy-kategoria_wiekowa a")).map(_.text.trim)
                           .filter(_.matches("""\d{1,2}""")).flatMap(age => AgeRating.normalize(s"$age+")),
        synopsis       = Option(root.select("div.entry-content > p").asScala.map(SynopsisProse.cleanSynopsis(_)).filter(_.nonEmpty).mkString("\n\n"))
                           .filter(_.length > 40))
    }
  }

  private[cinemas] def parsePage(html: String, today: LocalDate): Seq[RawSlot] =
    Jsoup.parse(html, BaseUrl).select("ul.products li.product").asScala.toSeq.flatMap(parseProduct(_, today))

  private def parseProduct(li: Element, today: LocalDate): Option[RawSlot] = {
    val rawTitle = Option(li.selectFirst("h2.woocommerce-loop-product__title")).map(_.text.trim).getOrElse("")
    for
      m        <- TitlePat.findFirstMatchIn(rawTitle)
      title     = m.group(1).nn.trim // `.nn`: the group is mandatory
      remainder = rawTitle.substring(m.end)
      dayMonth <- ScrapeDates.parseDayMonth(remainder)
      time     <- ScrapeClock.parseHHmm(remainder)
      date     <- ScrapeDates.upcomingDate(dayMonth, today)
    yield RawSlot(
      title      = title,
      dateTime   = date.atTime(time),
      bookingUrl = Option(li.selectFirst("a.ast-loop-product__link")).map(_.attr("abs:href")).filter(_.nonEmpty),
      poster     = Option(li.selectFirst("img[data-src]")).map(_.attr("data-src")).filter(_.nonEmpty).map(ResizedPoster.fullSize)
    )
  }
}
