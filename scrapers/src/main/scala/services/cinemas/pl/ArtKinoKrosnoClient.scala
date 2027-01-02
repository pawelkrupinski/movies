package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, LocalTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Element, Node, TextNode}
import services.cinemas.common.{ScrapeClock, ScrapeDates, ScraperParse}
import services.cinemas.common.{ListingPageScraper, ScrapedSlot, SlotsToMovies}
import services.titles.FormatTags
import tools.{HttpFetch, TimeValue}

/**
 * artKino — the cinema of Regionalne Centrum Kultur Pogranicza in Krosno. Its
 * repertoire at `artkino.rckp.krosno.pl/strona-375-repertuar.html` is a single
 * server-rendered article (`div.tresc`) whose body is one `<p>` per screening
 * day:
 *   - a leading `<span style="font-size: x-large;">DD month (weekday)</span>`
 *     date header ("26 czerwca (piątek)") — day + Polish genitive month, NO
 *     year, so `today` anchors year inference.
 *   - then `<br/>`-separated screening lines, each `HH:MM - <a href="/wydarzenie-…">TITLE</a>`.
 *
 * Everything is on the one page (title, dates, times, detail link) — no
 * per-film detail fetch. The page carries ONLY film screenings (a culture
 * centre's other programming lives elsewhere on the site), so no
 * [[OnlyMovieEventsFilter]]. Titles are published ALL-CAPS, recased via
 * [[ScraperParse.sentenceCase]]. Previously scraped from Filmweb, which had
 * silently gone empty for the venue.
 */
class ArtKinoKrosnoClient(http: HttpFetch, override val cinema: Cinema = KinoArtKino,
                          today: => LocalDate)
    extends ListingPageScraper(http, ArtKinoKrosnoClient.RepertoireUrl, ArtKinoKrosnoClient.RepertoireUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    ArtKinoKrosnoClient.parse(html, cinema, today)
}

object ArtKinoKrosnoClient {

  val BaseUrl       = "https://artkino.rckp.krosno.pl"
  val RepertoireUrl = s"$BaseUrl/strona-375-repertuar.html"

  // "26 czerwca" → day + Polish genitive month (the weekday in parens is ignored).
  private val DatePat = ScrapeDates.DayMonthPat

  def parse(html: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)

    val slots = document.select("div.tresc p").asScala.toSeq.flatMap(slotsIn(_, today))

    SlotsToMovies.basic(slots, cinema)
  }

  // The "/2D dubbing/" or "/napisy/" note after a title.
  private val versionNote = """^\s*/([^/]+)/\s*$""".r

  /** A `<p>`'s screenings, each under the day header last seen -- usually the one that opens the paragraph, but
   *  "6 stycznia" and "7 stycznia" shared one (2027-01). A `<p>` with no header (the photo banner, the empty
   *  `&nbsp;` spacers) yields nothing. Read by walking the `<p>` in document order and
   *  pairing each film anchor with the most recent `HH:MM` seen before it.
   *
   *  Deliberately not "the anchor's previous sibling": the venue has published
   *  the same line in at least two shapes — the flat `HH:MM - <a>TITLE</a>`,
   *  and one where the time sits in its own coloured `<span>` with the anchor
   *  buried several spans deeper (`<span><span>13:45 -</span> <a>PUCIO</a></span>`).
   *  A time is CONSUMED by the anchor it pairs with, so an anchor with no time
   *  of its own yields nothing rather than borrowing the previous line's. */
  private def slotsIn(p: Element, today: LocalDate): Seq[ScrapedSlot] = {
    val slots            = scala.collection.mutable.ListBuffer.empty[ScrapedSlot]
    var pending: Option[LocalTime] = None
    var versionOpen      = false   // the "/2D dubbing/" note follows its title link

    val dated = ScrapeDates.underDayHeaders(p.nodeStream().iterator.asScala.toSeq)(Function.unlift(dayHeader(_, today).map(Some(_))))(
      (node, day) => Seq(node -> day))
    dated.foreach {
      case (text: TextNode, _) =>
        ScrapeClock.parseHHmm(text.text).foreach(time => { pending = Some(time); versionOpen = false })
        if versionOpen then versionNote.findFirstMatchIn(text.text).foreach { note =>
          slots.lastOption.foreach(last => slots.update(slots.size - 1, last.copy(format = FormatTags.formatTokensIn(note.group(1).nn)))) // `.nn`: the group is mandatory
          versionOpen = false
        }
      case (link: Element, date) if link.tagName == "a" && link.attr("href").contains("wydarzenie") =>
        val title = ScraperParse.sentenceCase(link.text.trim)
        for
          time <- pending if title.nonEmpty
          dt   <- TimeValue.of(LocalDateTime.of(date, time))
        do {
          val page = Option(link.attr("abs:href")).filter(_.nonEmpty)
          slots += ScrapedSlot(title, dt, bookingUrl = page, filmUrl = page)
          pending = None
          versionOpen = true
        }
      case _ => ()
    }

    slots.toList
  }

  /** The day a node of the `font-size: x-large` header names, its year read
   *  from `today`. The article runs across New Year ("28 grudnia" to "7
   *  stycznia"), so a day just gone stays in the past. */
  private def dayHeader(node: Node, today: LocalDate): Option[LocalDate] =
    for
      header <- Some(node).collect { case text: TextNode if text.parent.is("span[style*=x-large]") => text.text }
      m      <- DatePat.findFirstMatchIn(header)
      month  <- monthOf(m.group(2).nn) // `.nn`: the group is mandatory
      date   <- ScrapeDates.monthDay(m.group(1).nn.toInt, month).flatMap(ScrapeDates.upcomingDate(_, today)) // `.nn`: the group is mandatory
    yield date

  /** The month number for a header's month word, falling back to its first
   *  three letters when the full word isn't a month — the headers are typed by
   *  hand and do get misspelled ("4 sieprnia"), which would otherwise drop a
   *  whole day of screenings. The three-letter prefixes are unambiguous across
   *  all twelve Polish months. */
  private def monthOf(word: String): Option[Int] =
    ScrapeDates.PolishMonths.get(word.toLowerCase(Locale.ROOT))
      .orElse(ScrapeDates.polishMonthAbbrev(word.take(3)))
}
