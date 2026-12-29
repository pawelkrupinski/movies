package services.cinemas.pl

import tools.Spaces.trimmed
import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.Json
import services.cinemas.common.{AgeRating, ListingLedger, ScrapeClock, ScraperParse, SiteEventId, SiteFilmId}
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{ChunkedCinemaScraper, SingleSiteScraper, DayChunks, PageDetails, FilmDetail, ScrapeHorizon}
import tools.{HttpFetch, HttpRead}
import services.cinemas.common.ScrapeRuntime

/**
 * Kino Nowe Horyzonty (Wrocław) — the largest arthouse cinema in Poland, with
 * nine screens and ~40 screenings a day. The visible `program.s` page only
 * shows the nearest advance-sale slot per film (a teaser list), so scraping it
 * caught a small fraction of the schedule. The full daily repertoire is served
 * by the `rep.json?dzien=DD-MM-YYYY` AJAX endpoint the day-picker calls
 * (`wczytajRepertuarNaDzien` → `ajaxRepertuar` in the site's JS): one day per
 * request, every screening of that day in a `lista` HTML blob. We fan out one
 * request per day across a week and read the full schedule off those blobs.
 *
 * Each `div.boks` in `lista` is a film (`op.s?id=` link + `a.tyt` title +
 * `span.ilustr` poster); its `div.seanserep a.xseans` anchors carry one slot
 * each — `eventId=` booking link, `HH:mm` as the link text, the date taken from
 * the day we requested. The per-film `op.s?id=` page adds runtime / year /
 * countries / genres / director / synopsis. `today` is injected so the day
 * window (and thus the fixture replay) is deterministic.
 */
class NoweHoryzontyClient(protected val http: HttpFetch, today: => LocalDate
) extends ChunkedCinemaScraper with SingleSiteScraper with PageDetails {

  val cinema: Cinema = KinoNoweHoryzonty
  override val detailGroup: String = "nowe-horyzonty"

  private val BaseUrl     = "https://www.kinonh.pl"
  // A constant forwardback keeps the recorded fixture URL stable between
  // recording and replay (FakeHttpFetch keys fixtures by the query string).
  private val Forwardback = s"$BaseUrl/program.s"
  private val DayFmt      = DateTimeFormatter.ofPattern("dd-MM-yyyy")
  private val FilmIdPat   = """op\.s\?id=(\d+)""".r

  private case class RawSlot(filmId: SiteFilmId, title: String, eventId: SiteEventId,
                             dateTime: LocalDateTime, bookingUrl: String, format: List[String])

  private def dayUrl(date: LocalDate): String =
    s"$BaseUrl/rep.json?dzien=${date.format(DayFmt)}&forwardback=$Forwardback"

  protected def siteUrl: String = BaseUrl

  /** Walk forward until the programme runs out, instead of fetching a fixed week.
   *
   *  `rep.json` answers for ANY date — it served Besson's "Joanna d'Arc" on
   *  2026-08-27 while the scrape only ever asked for seven days — so a fixed window
   *  silently hid every screening past it. That is the horizon cap `ScrapeHorizon`
   *  exists to forbid, and it is not a small tail here: this is the country's
   *  largest arthouse, and what lives past a week is precisely its retrospectives
   *  and Mistrzowie Kina cycles. The site's own day-picker advertises only five
   *  days, so there is no nav to read — the days have to be probed.
   *
   *  Bounded by `ScrapeHorizon.MaxDays` and stopped by `ScrapeHorizon.MaxEmptyDays` consecutive
   *  blank days, so a venue that keeps publishing keeps being read while a dormant
   *  one costs a fortnight of small requests and no more. A day that FAILS to fetch
   *  counts as blank for the stop rule, exactly as `MsiClient` treats a failed
   *  month: a missing day is indistinguishable from a quiet one, and treating it as
   *  "keep going" would walk two years on every blip.
   *
   *  Days are grouped [[DayChunks.PerChunk]] to a chunk so widening the window costs
   *  chunk TASKS in weeks rather than days — the fan-out that
   *  `project_scrape_caps_count_venues_not_tasks` is about. */
  def planChunks()(using ListingLedger): Seq[String] =
    DayChunks.keys(ScrapeHorizon.liveDays(today) { day =>
      listaHtml(HttpRead.page(http, dayUrl(day))).exists(FilmIdPat.findFirstIn(_).isDefined)
    })

  /** One chunk's days → their films (slots grouped by film id). A throw
   *  reschedules just this chunk's task. */
  def fetchChunk(key: String)(using ListingLedger): Seq[CinemaMovie] =
    moviesFrom(DayChunks.days(key).flatMap { d =>
      listaHtml(HttpRead.page(http, dayUrl(d))).toSeq.flatMap(parseDay(_, d))
    })

  private def moviesFrom(slots: Seq[RawSlot]): Seq[CinemaMovie] =
    slots.groupBy(_.filmId).toSeq.flatMap { case (filmId, group @ (primary +: _)) =>
      val showtimes  = group.distinctBy(_.eventId).sortBy(_.dateTime)
                         .map(s => Showtime(s.dateTime, Some(s.bookingUrl), None, s.format))
      if showtimes.isEmpty then None
      // No listing poster on purpose: the `span.ilustr` background-image is a
      // gallery still (`glw_…_mini.jpg`), not the film poster. We leave it None
      // so detail enrichment supplies the real `div.plakat` poster — the merge
      // (`slot.posterUrl.orElse(detail)`) keeps any listing value, so emitting
      // the still here would permanently shadow the correct poster.
      else Some(CinemaMovie(
        movie     = Movie(title = primary.title),
        cinema    = cinema,
        filmUrl   = Some(s"$BaseUrl/op.s?id=$filmId"),
        showtimes = showtimes
      ))
      case (_, _) => None // groupBy makes no empty group
    }

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl (`https://www.kinonh.pl/op.s?id=<id>`). None on fetch failure
   *  so the task stays stale and is retried.
   */
  protected def detailParser: String => FilmDetail = NoweHoryzontyClient.parseDetail

  /** Pull the `lista` HTML blob out of a `rep.json` response. */
  private def listaHtml(body: String): Option[String] =
    Json.parse(body).as[NoweHoryzontyWire.Day].lista.filter(_.trim.nonEmpty)   // not JSON: a failed read, thrown

  /** Parse one day's `lista` blob: each `div.boks` is a film, its
   *  `div.seanserep a.xseans` anchors are that day's slots. The date is the
   *  `date` we requested — the blob carries only the `HH:mm` time per slot. */
  private def parseDay(lista: String, date: LocalDate): Seq[RawSlot] =
    for
      card    <- Jsoup.parse(lista).select("div.boks").asScala.toSeq
      a       <- Option(card.selectFirst("a.tyt[href^=\"op.s?id=\"]")).orElse(Option(card.selectFirst("a[href^=\"op.s?id=\"]"))).toSeq
      filmId  <- FilmIdPat.findFirstMatchIn(a.attr("href")).map(_.group(1).nn).toSeq // `.nn`: the group is mandatory
      title    = a.text.trim if title.nonEmpty
      row     <- card.select("div.seanserep").asScala.toSeq
      format   = NoweHoryzontyClient.versionOf(row)
      slot    <- row.select("a.xseans[href]").asScala.toSeq
      href     = slot.attr("href")
      eventId <- NoweHoryzontyClient.EventIdPat.findFirstMatchIn(href).map(_.group(1).nn) // `.nn`: the group is mandatory
      time    <- ScrapeClock.parseHHmm(slot.text.trim)
    yield RawSlot(SiteFilmId(filmId), title, SiteEventId(eventId), date.atTime(time), if href.startsWith("http") then href else s"$BaseUrl/$href", format)
}

object NoweHoryzontyClient {

  /** The version label opening a screening row: `<span class='labe napisy wersja'>` (Polish subtitles) or `dubbing`; the
   *  other labels (a talk, a children's session, English-only subtitles) bill no version. */
  private def versionOf(row: org.jsoup.nodes.Element): List[String] =
    row.select("span.labe").asScala.toList.flatMap(_.classNames.asScala).collect {
      case "napisy" | "polskieiangielskienapisy" => "NAP"
      case "dubbing"                             => "DUB"
    }.distinct

  private val EventIdPat = """eventId=(\d+)""".r

  // "gatunek: dramat, komedia<br>kategoria wiekowa: 12+" in the credit heading
  private val AgeInHeading = """(?i)kategoria wiekowa:\s*(\d{1,2})\+""".r

  // A bare foreign-language label (`FR:` / `EN:` …) inside the synopsis container
  // marks the start of a translated copy of the plot — text + everything after it
  // isn't part of the Polish synopsis. The leading `&nbsp;` survives jsoup `.text`
  // as U+00A0, so callers normalise it before matching.
  private val ForeignLangLabel = """(?i)^(fr|en|eng|de|es|it)\s*:$""".r

  /** Extract the Polish synopsis prose from the `div.txt.wciecia.opisf` block.
   *  The block also wraps a `gatunek:` genre `<h4>` (and other event-note `<h4>`s)
   *  plus, for some films, a foreign-language version of the plot behind a bare
   *  `FR:` / `EN:` label `<h4>`. Drop everything from the foreign label onward, then
   *  let [[SynopsisProse.cleanSynopsis]] strip the `<h4>` labels and join the
   *  remaining `<p>` paragraphs with blank lines — the old `selectFirst("… p")`
   *  kept only the FIRST paragraph, truncating multi-paragraph synopses. */
  private def synopsisProse(container: org.jsoup.nodes.Element): String = {
    val el = container.clone()
    el.children.asScala
      .find(c => c.tagName == "h4" && ForeignLangLabel.matches(c.text.trimmed))
      .foreach { marker =>
        marker.nextElementSiblings().asScala.toList.foreach(_.remove())
        marker.remove()
      }
    SynopsisProse.cleanSynopsis(el, "h4")
  }

  private def crrow(document: org.jsoup.nodes.Document, label: String): Option[String] =
    document.select("div.crrow").asScala.find(_.text.toLowerCase(Locale.ROOT).contains(label))
      .map(_.text.replaceFirst(s"(?i)^[^:]*:\\s*", "").trim).filter(_.nonEmpty)

  /** Parse the op.s film page for metadata. Selectors mirror the page's
   *  `czas:` / `produkcja:` / `gatunek:` credit rows plus the synopsis block. */
  def parseDetail(html: String): FilmDetail = {
    val document = Jsoup.parse(html)
    val runtime = crrow(document, "czas").flatMap(ScrapeRuntime.firstNumberIn)
    val prod    = crrow(document, "produkcja")
    val year    = prod.flatMap(ScraperParse.yearTokenIn)
    val countries = prod.map(s => ScraperParse.YearToken.replaceAllIn(s, "")).map(_.trim.stripSuffix(","))
                      .toSeq.flatMap(ScraperParse.commaItems)
    val genreRaw = crrow(document, "gatunek")
      .orElse(Option(document.selectFirst("h4:contains(gatunek)")).map(_.text))
      .map(_.replaceFirst("(?i)^[^:]*:\\s*", "").trim)
      // The genre run is sometimes followed by an age-rating clause in the same
      // element ("Dramat, Kryminał Kategoria Wiekowa: 16+") — drop it.
      .map(_.split("(?i)kategoria").headOption.getOrElse("").trim).filter(_.nonEmpty)
    val genres  = genreRaw.toSeq.flatMap(_.split("[,/]").map(_.trim).filter(_.nonEmpty))
                    .map(tools.TextNormalization.titleCaseIfAllLower)
    // One link holds every director: "," between names, ";" between an anthology's segments.
    val director = Option(document.selectFirst("h4:contains(reż.) a")).map(_.text.trim)
                    .filter(_.nonEmpty).toSeq.flatMap(_.split("[,;]").map(_.trim).filter(_.nonEmpty))
    val original = Option(document.selectFirst("h4.tytulorg")).map(_.text.trim).filter(_.nonEmpty)
    val synopsis = Option(document.selectFirst("div.txt.wciecia.opisf")).map(synopsisProse).filter(_.length > 20)
    val poster   = Option(document.selectFirst("div.plakat img[src]")).map(_.attr("src"))
                    .filter(_.nonEmpty).map(u => if u.startsWith("http") then u else s"https://www.kinonh.pl/${u.stripPrefix("/")}")
    val cast      = crrow(document, "obsada").toSeq.flatMap(ScraperParse.commaItems)
    val ageRating = AgeRating.normalize(document.select("h4").asScala.map(_.text).flatMap(AgeInHeading.findFirstMatchIn).map(_.group(1).nn + "+").headOption) // `.nn`: the group is mandatory
    val trailer   = document.select("div[data-video-typ=youtube][data-video-link]").asScala.map(_.attr("data-video-link").trim)
                      .find(_.nonEmpty).flatMap(id => ScraperParse.canonicalTrailer(s"https://www.youtube.com/watch?v=$id"))
    FilmDetail(synopsis = synopsis, director = director, cast = cast, runtimeMinutes = runtime, releaseYear = year, originalTitle = original,
      countries = countries, genres = genres, posterUrl = poster, ageRating = ageRating, trailerUrl = trailer)
  }
}
