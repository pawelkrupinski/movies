package services.cinemas.pl

import java.time.LocalDateTime
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeImages, ScraperParse}
import services.cinemas.common.{SluggedScreening, SlotsToMovies}
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{SingleSiteScraper, PageDetails, FilmDetail}
import tools.{HttpFetch, HttpRead}
import services.cinemas.common.ScrapeRuntime

/**
 * Kino Amondo (Warszawa). The `/repertuar/` page groups screenings into day
 * panes (`div#schedule-YYYY-MM-DD`); each film block carries its title, genre,
 * per-screening room+time, poster and booking link. The `/movies/<slug>` detail
 * page adds director, production countries, year and the full synopsis.
 */
class AmondoClient(protected val http: HttpFetch
) extends SingleSiteScraper with PageDetails {

  val cinema: Cinema = KinoAmondo

  private val BaseUrl    = "https://kinoamondo.pl"
  private val RepertoireUrl = s"$BaseUrl/repertuar/"
  private val SlugPat    = """/movies/([^/]+)/""".r

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val document = Jsoup.parse(HttpRead.page(http, RepertoireUrl))

    val slots = document.select("div[id^=schedule-]").asScala.toSeq.flatMap { pane =>
      val date = pane.id.stripPrefix("schedule-")
      pane.select("div.movie-tabs").asScala.toSeq.flatMap(block => blockSlots(block, date))
    }

    SlotsToMovies.bySlug(slots, cinema, slug => s"$BaseUrl/movies/$slug/", distinctBy = SlotsToMovies.byTimeAndRoom)
  }

  override val detailGroup: String = "amondo"

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl (e.g. `https://kinoamondo.pl/movies/<slug>/`). None on fetch
   *  failure so the task stays stale and is retried rather than recording an
   *  empty result as fresh.
   */
  protected def detailParser: String => FilmDetail = AmondoClient.parseDetail

  private def blockSlots(block: Element, date: String): Seq[SluggedScreening] = {
    val title  = Option(block.selectFirst("h3.no-underline")).map(_.text.trim).filter(_.nonEmpty)
    val slug   = Option(block.selectFirst("a[href*=/movies/]")).map(_.attr("href"))
                   .flatMap(h => SlugPat.findFirstMatchIn(h).map(_.group(1).nn)) // `.nn`: the group is mandatory
    val genres = Option(block.selectFirst("span.title")).map(_.text.trim).filter(_.nonEmpty)
                   .toSeq.flatMap(_.split("[,/]").map(_.trim).filter(_.nonEmpty)).map(tools.TextNormalization.titleCaseIfAllLower)
    val poster = Option(block.selectFirst("img[src]")).flatMap(ScrapeImages.largestImageSource).map(abs).map(ResizedPoster.fullSize)
    title.toSeq.flatMap { t =>
      block.select("div.time-wrap span.time").asScala.toSeq.flatMap { span =>
        val (room, time) = AmondoClient.roomAndTime(span.text)
        time.flatMap(AmondoClient.parseDateTime(date, _)).map { dt =>
          val booking = Option(block.selectFirst("a.gooutButton[href]")).map(_.attr("href")).filter(_.nonEmpty)
          SluggedScreening(slug.getOrElse(t), t, genres, dt, booking, poster, room)
        }
      }
    }
  }

  private def abs(u: String): String = AmondoClient.absoluteUrl(u, BaseUrl)
}

object AmondoClient {

  private val TimePat = ScrapeClock.ClockParts.r

  /** A showtime's text, "Sala II, 20:00": the room before its last comma (none when the text is the clock alone) and the clock after. */
  def roomAndTime(text: String): (Option[String], Option[String]) = {
    val parts = text.split(",").map(_.trim).filter(_.nonEmpty)
    (Option.when(parts.length > 1)(parts.init.mkString(", ")), parts.lastOption)
  }

  /** `url` as the page at `baseUrl` means it: kept when absolute, given the scheme when protocol-relative, else joined to the host. */
  def absoluteUrl(url: String, baseUrl: String): String =
    if url.startsWith("http") then url
    else if url.startsWith("//") then s"https:$url"
    else s"$baseUrl/${url.stripPrefix("/")}"

  def parseDateTime(date: String, time: String): Option[LocalDateTime] =
    TimePat.findFirstMatchIn(time).flatMap(m => ScraperParse.isoDateTime(s"${date}T${pad(m.group(1).nn)}:${m.group(2)}:00")) // `.nn`: the group is mandatory

  private def pad(s: String): String = if s.length == 1 then s"0$s" else s

  private def infoLi(document: org.jsoup.nodes.Document, label: String): Option[String] =
    document.select("ul.movie-info li").asScala.find(_.text.toLowerCase(Locale.ROOT).contains(label))
      // `(?iu)`, not `(?i)`: Java folds ASCII only without UNICODE_CASE, so an
      // UPPERCASE label carrying a diacritic never matched its lowercase form and
      // rode into the value — prod stored a director of "REŻYSERIA Lee Chang-dong".
      // Same ASCII-only trap as `\w` not matching "września".
      .map(_.text.replaceFirst(s"(?iu)^[^A-Za-zÀ-ž0-9]*$label[:\\s]*", "").trim).filter(_.nonEmpty)

  /** The prose Amondo prints under the page's `<h1>`, booking link dropped; none for a page without an `<h1>`. */
  private def headerProse(document: org.jsoup.nodes.Document): Option[String] =
    Option(document.selectFirst("h1")).map(_.parent.select("> p").asScala.toSeq
      .map(p => { val c = p.clone(); c.select("a.gooutButton").remove(); c.text.trim })
      .filter(_.nonEmpty).mkString(" "))

  private def longWords(text: String): Set[String] =
    """[\p{L}]{5,}""".r.findAllIn(text.toLowerCase(Locale.ROOT)).toSet

  /** Does the "Szczegóły" block describe ANOTHER film than the page's header? Amondo's CMS
   *  sometimes pastes one film's details block into another's page — "Miłość, śmierć i
   *  dojrzewanie w Camp Miasma" carried Cognetti's "Kwiat ośmiu gór" (2024, 80 min). Where both
   *  describe the film they are the same text (every other recorded page overlaps ≥0.98); a
   *  mis-pasted block shares almost no words with the header (0.02-0.03). Only judged when both
   *  are substantial prose, so a short header or an empty block is never read as a mismatch. */
  private def detailsDescribeAnotherFilm(document: org.jsoup.nodes.Document): Boolean = {
    val header = headerProse(document).fold(Set.empty[String])(longWords)
    val plot   = Option(document.selectFirst("div.filmPosterSection__plot")).map(_.text).fold(Set.empty[String])(longWords)
    header.sizeIs >= 10 && plot.sizeIs >= 10 &&
      (header & plot).size.toDouble / math.min(header.size, plot.size) < 0.3
  }

  def parseDetail(html: String): FilmDetail = {
    val document  = Jsoup.parse(html)
    if detailsDescribeAnotherFilm(document) then FilmDetail()
    else {
      val prod = infoLi(document, "produkcja")
      val year = prod.flatMap(ScraperParse.yearTokenIn)
      val countries = prod.map(s => s.replaceAll("""\b(?:19|20)\d{2}\b.*$""", "").trim)
                        .toSeq.flatMap(ScraperParse.commaItems)
      FilmDetail(
        runtimeMinutes = infoLi(document, "czas trwania").flatMap(ScrapeRuntime.firstNumberIn),
        releaseYear    = year,
        ageRating      = Option(document.selectFirst("span.certificate")).map(_.text.trim).filter(_.nonEmpty),
        trailerUrl     = Option(document.selectFirst("a.venobox[href]")).map(_.attr("href"))
                           .flatMap(ScraperParse.canonicalTrailer),
        countries      = countries,
        director       = infoLi(document, "reżyseria").toSeq.flatMap(ScraperParse.commaItems),
        // The plot lives in `div.filmPosterSection__plot`, but the DOM varies:
        // sometimes the prose is inside that div (prefixed with a "KUP BILET"
        // booking anchor), sometimes the div is empty and the prose sits in a
        // sibling <p> next to the booking <p>. Combine the plot div with its
        // sibling paragraphs, dropping the "KUP BILET" anchor either way.
        synopsis       = Option(document.selectFirst("div.filmPosterSection__plot")).flatMap { plot =>
                           Option(plot.parent).map { blurb =>
                             val plotText = SynopsisProse.cleanSynopsis(plot, "a")
                             val paraText = blurb.select("> p").asScala.toSeq
                               .filter(p => Option(p.selectFirst("a.gooutButton")).isEmpty)
                               .map(_.text.trim).filter(_.nonEmpty)
                             SynopsisProse.stripUrls((plotText +: paraText).filter(_.nonEmpty).mkString(" ").trim)
                           }
                         }.filter(_.length > 20)
      )
    }
  }
}
