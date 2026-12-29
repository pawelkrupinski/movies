package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{FilmPageCard, ListingPageScraper, SlotsToMovies, ScrapeClock, ScrapeDates}
import tools.HttpFetch
import tools.RegexText.rx

/**
 * Kino za Rogiem Cafe (Rzeszów) — a small independent cinema running a custom
 * WordPress theme at `kzrcafe.pl`. The repertoire page (`/repertuar/`) renders
 * ALL upcoming screenings in one static response with no per-day pagination.
 *
 * Each screening is an `article.news-v9` card inside the film-post grid
 * (`section.blog-classic-v6`). The card contains:
 *  - A blue `div.ffb-html-1` with a date/time label in one of three formats:
 *      - "Dzisiaj, HH:MM"     → today
 *      - "Jutro, HH:MM"       → tomorrow
 *      - "DD miesiąca YYYY, HH:MM"  → e.g. "09 czerwca 2026, 17:00"
 *  - `h2.news-v9-title a[href=/film/<slug>/]` → film title and slug.
 *
 * Booking is a reservation form embedded on the film detail page; there is no
 * online ticketing system, so `bookingUrl` is always `None`. The film URL
 * (`filmUrl`) is set to the cinema's own `/film/<slug>/` page.
 *
 * Films with multiple upcoming screenings each produce multiple cards, so we
 * aggregate by film slug (the last path segment of the `/film/<slug>/` URL).
 */
class KinoZaRogiemCafeClient(
  http:             HttpFetch,
  override val cinema: Cinema,
  today:            => LocalDate
) extends ListingPageScraper(http, KinoZaRogiemCafeClient.RepertoireUrl, KinoZaRogiemCafeClient.BaseUrl) {

  import KinoZaRogiemCafeClient.*

  protected def parsePage(html: String): Seq[CinemaMovie] =
    SlotsToMovies.byFilmPage(parseDocument(Jsoup.parse(html), today), cinema, slug => s"$BaseUrl/film/$slug/")
}

object KinoZaRogiemCafeClient {

  val BaseUrl       = "https://kzrcafe.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar/"

  // "Dzisiaj, 11:00" or "Jutro, 17:30"
  private val RelativeDatePat = rx"""(Dzisiaj|Jutro),\s*(${ScrapeClock.ClockText})"""

  // /film/<slug>/ URL
  private val SlugPat = """/film/([^/]+)/""".r

  // The blue label sits just after the last <span> closing the background overlay.
  // CSS colour "#2e3192" is the distinctive blue box.  (?s) enables DOTALL so
  // the `.*?` bridges any whitespace/newlines between the property and the tags.
  private val BlueLabelPat =
    """(?s)background-color: #2e3192.*?</span></span>([^<]+)""".r

  private[cinemas] def parseDocument(document: Document, today: LocalDate): Seq[FilmPageCard] = {
    // The film-post grid is the section containing blog-classic-v6 posts of
    // type "film". Each wrapping div has class "post-wrapper … film …".
    document.select("div.post-wrapper.film").asScala.toSeq.flatMap { wrapper =>
      val article = Option(wrapper.selectFirst("article.news-v9"))

      val dateTime: Option[LocalDateTime] = article.flatMap { a =>
        // The date/time label is encoded in inline style — cheapest extraction is
        // from the raw outerHtml of the article's own HTML snippet.
        val raw = a.outerHtml
        BlueLabelPat.findFirstMatchIn(raw)
          .map(_.group(1).nn.trim) // `.nn`: the group is mandatory
          .flatMap(parseLabel(_, today))
      }

      val titleAnchor = article.flatMap(a => Option(a.selectFirst("h2.news-v9-title a[href]")))
      val title       = titleAnchor.map(_.text.trim).filter(_.nonEmpty)
      val filmSlug    = titleAnchor
        .flatMap(a => SlugPat.findFirstMatchIn(a.attr("href")).map(_.group(1).nn)) // `.nn`: the group is mandatory

      for
        dt   <- dateTime
        t    <- title
        slug <- filmSlug
      yield FilmPageCard(t, slug, dt, posterUrl = posterOf(wrapper))
    }
  }

  // The card's poster is the background image of the overlay div after the article: `style="background-image: url(…);"`.
  private val BackgroundImagePat = """background-image:\s*url\(\s*['"]?([^'")\s]+)""".r

  private def posterOf(wrapper: Element): Option[String] =
    Option(wrapper.selectFirst("div.news-v9-bg-inner")).map(_.attr("style"))
      .flatMap(BackgroundImagePat.findFirstMatchIn).map(_.group(1).nn).filter(_.startsWith("http")) // `.nn`: the group is mandatory

  /** Parse the label text from the blue box into a `LocalDateTime`. */
  private[cinemas] def parseLabel(label: String, today: LocalDate): Option[LocalDateTime] = {
    // "Dzisiaj, HH:MM" / "Jutro, HH:MM"
    RelativeDatePat.findFirstMatchIn(label).flatMap { m =>
      val base = if m.group(1).nn == "Dzisiaj" then today else today.plusDays(1) // `.nn`: the group is mandatory
      ScrapeClock.atClock(base, m.group(2).nn) // `.nn`: the group is mandatory
    }.orElse {
      // "09 czerwca 2026, 17:00"
      for
        date <- ScrapeDates.parseDayMonthYear(label)
        time <- ScrapeClock.parseHHmm(label)
      yield date.atTime(time)
    }
  }
}
