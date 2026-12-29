package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.ScrapeClock
import services.cinemas.common.{ListingPageScraper, ScrapedSlot, SlotsToMovies}
import tools.HttpFetch
import tools.RegexText.rx

/**
 * Kino Karolinka (CK Karolinka, Lubliniec) — a mixed cultural venue whose
 * events list at `karolinka.art.pl/wydarzenia` is server-rendered, one
 * `div.event-item` per event (films AND concerts/theatre share the markup).
 * A FILM is identified by its heading containing "| Kino Karolinka" and a
 * single screening time (`…, godz. HH:MM`); non-film events carry neither.
 * Per event:
 *   - `h2[class*=--heading]` → "<Film Title> | Kino Karolinka [| <series>]";
 *     the title is the first pipe-segment
 *   - `time[class*=--date]` `datetime` attr → ISO date "YYYY-MM-DD" (year present)
 *   - the `time`'s span text → "…, godz. HH:MM"
 *   - `a[class*=--buy-ticket-button]` → booking link
 *
 * Previously scraped from Filmweb, which had silently gone empty for the venue.
 */
class KinoKarolinkaClient(http: HttpFetch, override val cinema: Cinema = KinoKarolinka)
    extends ListingPageScraper(http, KinoKarolinkaClient.RepertoireUrl, KinoKarolinkaClient.BaseUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    KinoKarolinkaClient.parse(html, cinema)
}

object KinoKarolinkaClient {

  val BaseUrl       = "https://karolinka.art.pl"
  val RepertoireUrl = s"$BaseUrl/wydarzenia"

  private val FilmMarker  = "Kino Karolinka"
  private val TimePat     = rx"""godz\.?\s*(${ScrapeClock.ClockText})"""

  def parse(html: String, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)

    val slots = document.select("div.event-item").asScala.toSeq.flatMap(parseEvent)

    SlotsToMovies.basic(slots, cinema)
  }

  /** A card is a film only when its heading carries the "Kino Karolinka" tag
   *  and it has a concrete `godz. HH:MM` time — that excludes concerts,
   *  theatre and multi-day festivals. */
  private def parseEvent(card: Element): Option[ScrapedSlot] =
    for
      heading <- Option(card.selectFirst("h2[class*=--heading]")).map(_.text.trim)
      if heading.contains(FilmMarker)
      timeElement  <- Option(card.selectFirst("time[class*=--date]"))
      date    <- ScrapeClock.isoDate(timeElement.attr("datetime"))
      time    <- TimePat.findFirstMatchIn(timeElement.text).flatMap(m => ScrapeClock.parseHHmm(m.group(1).nn)) // `.nn`: the group is mandatory
      // Headings are "<Film Title> | Kino Karolinka [| <series>]" — the film
      // title is the first pipe-segment; the rest are venue/series tags.
      title    = heading.split("\\|").headOption.getOrElse("").trim if title.nonEmpty
    yield ScrapedSlot(
      title      = title,
      dateTime   = LocalDateTime.of(date, time),
      bookingUrl = Option(card.selectFirst("a[class*=--buy-ticket-button]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      filmUrl    = Option(card.selectFirst("a[class*=--main-link]")).map(_.attr("abs:href")).filter(_.nonEmpty),
      posterUrl  = Option(card.selectFirst("img.img-responsive[src]")).map(_.attr("abs:src")).filter(_.nonEmpty)
    )
}
