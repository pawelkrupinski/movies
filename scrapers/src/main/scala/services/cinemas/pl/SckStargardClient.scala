package services.cinemas.pl

import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeDates, ScrapeImages}
import services.cinemas.common.{ListingFacts, ListingPageScraper, ScrapedSlot, ScraperParse, SlotsToMovies}
import services.titles.FormatTags
import tools.HttpFetch

/**
 * Kino SCK — Stargardzkie Centrum Kultury (Stargard). Its repertoire at
 * `sck.stargard.pl/repertuar-kina/` is a WordPress (Avada/Fusion) page with no
 * JSON-LD and no JSON API — plain server-rendered HTML. Previously scraped via
 * biletyna.pl, which had stopped carrying the film programme.
 *
 * The page lists one `div.movie-wrapper` per film, each self-contained:
 *   - `.movie-title`                     → the (already clean) title
 *   - `.movie-tags span.movie-tag`       → loose format words ("2d", "dubbing",
 *                                          "napisy") we map to `Showtime.format`
 *                                          display tokens
 *   - `.movie-poster img`                → poster URL (the real src hides in
 *                                          `data-orig-src`; `src` is a lazyload
 *                                          SVG placeholder)
 *   - `.movie-seances a[data-seance_link]` → one booking anchor per screening.
 *     `data-seance_link` carries the FULL "YYYY-MM-DD HH:MM:SS" datetime (so no
 *     year inference is needed) and the anchor `href` is the rezerwacje.sck
 *     booking link. The anchor's visible text is the HH:MM plus a tooltip span;
 *     we read the date+time off the attribute, not the text.
 *
 * Wrappers with no `data-seance_link` are "coming soon" announcements (a
 * `.movie-date` "od DD.MM.YYYY" with no bookable screenings) — they yield no
 * showtimes and are dropped by [[SlotsToMovies.basic]].
 *
 * The page is purely film screenings (no concerts/kabaret/theatre), so
 * [[OnlyMovieEventsFilter]] is not mixed in.
 */
class SckStargardClient(http: HttpFetch, override val cinema: Cinema = KinoSCK)
    extends ListingPageScraper(http, SckStargardClient.RepertoireUrl, SckStargardClient.RepertoireUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    SckStargardClient.parse(html, cinema)
}

object SckStargardClient {

  val BaseUrl       = "https://sck.stargard.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar-kina/"

  def parse(html: String, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)

    val slots = document.select("div.movie-wrapper").asScala.toSeq.flatMap(parseFilm)

    SlotsToMovies.basic(slots, cinema)
  }

  /** One film's slots: its title/poster/format plus one [[ScrapedSlot]] per
   *  bookable `data-seance_link` anchor. A wrapper with no such anchor (a
   *  "coming soon" announcement) yields nothing. */
  private def parseFilm(wrapper: Element): Seq[ScrapedSlot] = {
    val title = Option(wrapper.selectFirst(".movie-title")).map(_.text.trim).filter(_.nonEmpty)
    title.toSeq.flatMap { filmTitle =>
      val poster = Option(wrapper.selectFirst(".movie-poster img"))
        .flatMap(img => ScrapeImages.imageUrl(img, "data-orig-src").orElse(ScrapeImages.largestImageUrl(img)))
        .filterNot(_.startsWith("data:")) // skip the lazyload SVG placeholder

      val format = wrapper.select(".movie-tags span.movie-tag").asScala.toSeq
        .flatMap(tag => FormatTags.FormatToken.get(tag.text.trim.toLowerCase(Locale.ROOT)))
        .distinct
        .toList

      val genres  = ScraperParse.genreNames(wrapper.select("div.movie-type span.movie-type").asScala.toSeq.map(_.text.trim).filter(_.nonEmpty))
      val filmUrl = Option(wrapper.selectFirst("div.movie-permalink a[href], div.movie-poster a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty)

      wrapper.select(".movie-seances a[data-seance_link]").asScala.toSeq.flatMap { anchor =>
        ScrapeDates.parseDateTime(anchor.attr("data-seance_link")).map { dt =>
          ScrapedSlot(
            title      = filmTitle,
            dateTime   = dt,
            bookingUrl = Option(anchor.attr("abs:href")).filter(_.nonEmpty),
            posterUrl  = poster,
            format     = format,
            filmUrl    = filmUrl,
            facts      = ListingFacts(genres = genres)
          )
        }
      }
    }
  }
}
