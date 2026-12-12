package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import play.api.libs.json.JsObject
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeImages, ScraperParse, SingleSiteScraper}
import services.cinemas.common.{DetailEnricher, DetailFetchOutcome, FilmDetail, SlotsToMovies, VenueCredits}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead, ReadOutcome, TimeValue}

/**
 * Kino Kreska — the cinema run by Studio Filmów Rysunkowych in Bielsko-Biała.
 * Screenings are served via the SFR CMS through a JSON/HTML hybrid endpoint
 * that returns rendered `<li>` tiles per screening:
 *
 *   POST /heroapp/terms/rest/load
 *   Body: offset=0&itemsPerLoading=200&filters[category]=Repertuar kinowy&orderBy=&lang=pl
 *
 * The response is JSON with `status: 0` (success) and an `items` field
 * containing raw HTML. Each tile is a `<li class="ajax-loading-items-manager__item">` with:
 *   - `div.std-horizontal-tile__time div` (first child)  → time `HH:MM`
 *   - `div.std-horizontal-tile__time div` (second child) → date `YYYY-MM-DD`
 *   - `a.std-link.std-link--hudge`                       → film title + per-event href
 *   - `a.std-button`                                     → booking link
 *
 * The `filters[category]=Repertuar kinowy` narrows results to cinema screenings
 * only, excluding the permanent "Wystawa Stała w OKU" exhibition slots and other
 * non-film events.
 *
 * Previously served from Filmweb; migrated when Filmweb stopped carrying the
 * venue's repertoire reliably.
 *
 * Each tile links the film's `/wydarzenie/<id>/<slug>` page, whose `div.std-text`
 * states what the venue knows of the film — a "reż. Natxo Leuza, Hiszpania 2025,
 * 85'" credit line or a "kraj, rok: … / Reżyseria: … / Obsada: … / Czas trwania:
 * 93’" block — above the synopsis. That page is the deferred detail
 * ([[DetailEnricher]], read by [[VenueCredits]]); its facts are the venue's own, so
 * the listing waits for it (`defersTmdbResolution`, the default). The page's
 * `og:image` is the site's default cover; the event's own image is its poster.
 */
class KinoKreskaClient(
  http:  HttpFetch,
  override val cinema: Cinema
) extends SingleSiteScraper with DetailEnricher {

  import KinoKreskaClient._

  override val detailGroup: String = "kino-kreska"

  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(http, ref).map(html => parseDetail(Jsoup.parse(html, BaseUrl)))

  protected def siteUrl: String = s"$BaseUrl/kino-kreska"

  /** A failed POST — a status, a refused redirect, a timeout — or an answer that is not
   *  the endpoint's envelope propagates: read as "" it was a venue with no screenings, a
   *  white scrape instead of a red one. Only the envelope's own empty answer (`status: 0`,
   *  no `items`, `allItemsAmount: 0`) is a week with nothing scheduled. */
  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    HttpRead.postJsonObject(http, TermsUrl, PostBody, "application/x-www-form-urlencoded")(listingOf(_, cinema)).required
}

object KinoKreskaClient {

  val BaseUrl  = "https://www.sfr.pl"
  val TermsUrl = s"$BaseUrl/heroapp/terms/rest/load"

  // Percent-encoded form body: filters[category]=Repertuar kinowy, returns only cinema events.
  val PostBody = "offset=0&itemsPerLoading=200&filters%5Bcategory%5D=Repertuar+kinowy&orderBy=&lang=pl"

  /** The terms endpoint's `envelope` read: its listing, the envelope's own empty answer (`status: 0`, no `items`,
   *  `allItemsAmount: 0`) a week with nothing scheduled, and anything else an unexpected body. */
  def listingOf(envelope: JsObject, cinema: Cinema): ReadOutcome[Seq[CinemaMovie]] = {
    def unexpected(why: String) = ReadOutcome.unexpectedBody(TermsUrl, why, envelope.toString)
    val total = (envelope \ "allItemsAmount").asOpt[Int]
    ((envelope \ "status").asOpt[Int], (envelope \ "items").asOpt[String].map(_.trim)) match {
      case (Some(0), Some(""))   => if (total.contains(0)) ReadOutcome.Answered(Seq.empty) else unexpected(s"no items for $total events")
      case (Some(0), Some(html)) => ReadOutcome.Answered(parse(html, cinema))
      case (status, items)       => unexpected(s"not the listing envelope (status $status, items ${items.isDefined})")
    }
  }

  private case class RawSlot(
    title:    String,
    dateTime: LocalDateTime,
    booking:  Option[String],
    filmUrl:  Option[String]
  )

  def parse(itemsHtml: String, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(itemsHtml, BaseUrl)
    val slots = document.select("li.ajax-loading-items-manager__item").asScala.toSeq.flatMap { li =>
      val timeDivs = li.select("div.std-horizontal-tile__time div").asScala.toSeq
      for {
        timeStr <- timeDivs.headOption.map(_.text.trim)
        dateStr <- timeDivs.drop(1).headOption.map(_.text.trim)
        time    <- ScrapeClock.parseHHmm(timeStr)
        date    <- TimeValue.of(LocalDate.parse(dateStr))
        titleEl <- Option(li.selectFirst("a.std-link.std-link--hudge"))
        title    = titleEl.text.trim if title.nonEmpty
      } yield RawSlot(
        title    = title,
        dateTime = LocalDateTime.of(date, time),
        booking  = Option(li.selectFirst("a.std-button")).map(_.attr("abs:href")).filter(_.nonEmpty),
        filmUrl  = Option(titleEl.attr("abs:href")).filter(_.nonEmpty)
      )
    }

    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.booking)) { (title, group, showtimes) =>
      CinemaMovie(
        movie     = Movie(FormatTags.stripFormatTags(title)),
        cinema    = cinema,
        filmUrl   = group.flatMap(_.filmUrl).headOption,
        showtimes = showtimes
      )
    }
  }

  /** A `/wydarzenie/<id>/<slug>` page: the venue's credits and synopsis in `div.std-text`
   *  (its "ZOBACZ ZWIASTUN" trailer link dropped), the event's own image beside them. */
  private[cinemas] def parseDetail(document: Document): FilmDetail = {
    val text   = Option(document.selectFirst("div.std-text"))
    val lines  = text.toSeq.flatMap { block =>
      val kept = block.clone()
      kept.select("a").remove()
      ScraperParse.blockLinesOf(kept)
    }
    val prose  = lines.filterNot(line => VenueCredits.statesFacts(line) || LabelLine.matches(line) || line == "ZOBACZ ZWIASTUN")
    val trailer = text.flatMap(block => block.select("a[href]").asScala.find(_.text.trim.equalsIgnoreCase("ZOBACZ ZWIASTUN")))
      .flatMap(link => ScraperParse.canonicalTrailer(link.attr("abs:href")))
    VenueCredits.parse(lines).copy(
      synopsis   = Some(prose.mkString("\n\n")).filter(_.length > 20),
      posterUrl  = Option(document.selectFirst("img.sticky-image__image")).flatMap(ScrapeImages.largestImageUrl),
      genres     = labelled(lines, "gatunek").toSeq.flatMap(ScraperParse.commaItems).map(_.capitalize),
      ageRating  = labelled(lines, "kategoria wiekowa"),
      trailerUrl = trailer,
      format     = labelled(lines, "język").filter(_.toLowerCase(java.util.Locale.ROOT).contains("napisy")).map(_ => "NAP").toList)
  }

  /** The value of a "<label>: <value>" line (the label compared lower-cased), empty values none. */
  private def labelled(lines: Seq[String], label: String): Option[String] =
    lines.iterator.map(_.split(":", 2)).collectFirst {
      case Array(name, value) if name.trim.equalsIgnoreCase(label) => value.trim
    }.filter(_.nonEmpty)

  /** "Gatunek: dramat", "kategoria wiekowa: 16+" — a short labelled line, never the synopsis. */
  private val LabelLine = """^[\p{L} ,.]{2,30}:\s*\S.{0,80}$""".r
}
