package services.cinemas.pl

import java.time.{Instant, LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeImages, ScraperParse}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{SingleSiteScraper, DetailEnricher, DetailFetchOutcome, FilmDetail, ScrapeHorizon, ListingPages}
import tools.{HttpFetch, HttpRead}

/**
 * Kino U-jazdowski (CSW Zamek Ujazdowski, Warszawa). The repertoire page lists
 * the day timestamps (`ut`, midnight epoch seconds) in its nav; each day's
 * `week.ajax?ut=N` returns that day's screening cards (title, time, a
 * director/country/year/runtime meta line, poster) linking to the film page.
 * The per-film page adds the synopsis. The date comes from the `ut`, so the
 * replay is deterministic. Booking is the film page (no stable deep-link).
 *
 * The nav only enumerates a short rolling window (it stopped one day after
 * "today" while `week.ajax` served far more), so advance days were silently
 * dropped. We union the nav `ut`s with a walk forward from today that follows
 * the programme for as long as it lasts — measured 2026-08-05, `week.ajax` was
 * still returning screenings 25 days out, four times the week we used to ask
 * for. See [[ScrapeHorizon.liveDays]].
 */
class UjazdowskiClient(
  http:  HttpFetch,
  today: => LocalDate
) extends SingleSiteScraper with DetailEnricher {


  val cinema: Cinema = Ujazdowski
  override val detailGroup: String = "ujazdowski"

  private val BaseUrl    = "https://u-jazdowski.pl"
  private val ListingUrl = s"$BaseUrl/kino/repertuar"
  private val UtPat      = """ut=(\d+)""".r
  private val SlugPat    = """/kino/repertuar/([a-z0-9-]+)""".r
  private val WarsawZone = models.TimeZones.Poland

  private case class RawSlot(slug: String, title: String, dateTime: LocalDateTime, meta: Option[String], poster: Option[String])

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val main   = HttpRead.page(http, ListingUrl)
    val navUts = UtPat.findAllMatchIn(main).map(_.group(1).nn).toSeq // `.nn`: the group is mandatory

    // Each day is read once, whether it arrived from the nav or from the walk
    // below — the walk has to parse a day to know whether the programme goes on,
    // so caching here is what keeps that from costing a second fetch.
    val byUt = scala.collection.mutable.LinkedHashMap.empty[String, Seq[RawSlot]]
    // A day whose read fails is not cached and reports itself: to the walk below, which counts
    // it, or — for a nav day — through ListingPages, either way leaving the listing incomplete.
    def slotsFor(ut: String): Seq[RawSlot] = byUt.get(ut).getOrElse {
      val slots = ut.toLongOption.map(Instant.ofEpochSecond(_).atZone(WarsawZone).toLocalDate)
        .fold(Seq.empty[RawSlot])(date =>
          // A day past the programme 404s: an answer — no slots — not a failed read.
          HttpRead.pageOrNone(http, s"$ListingUrl/week.ajax?ut=$ut").fold(Seq.empty[RawSlot])(parseDay(_, date)))
      byUt.update(ut, slots)
      slots
    }

    ListingPages.reportFailed(navUts.map(ut => Try(slotsFor(ut))))
    // `ut` is the day's midnight-Warsaw epoch (DST-aware). Walk forward from
    // today for as long as the programme runs; a missing day 404s → no slots,
    // and enough of those in a row ends the walk.
    val _ = ScrapeHorizon.liveDays(today) { day => // the dates walked: what they hold was gathered on the way
      slotsFor(day.atStartOfDay(WarsawZone).toEpochSecond.toString).nonEmpty
    }
    val slots = byUt.values.toSeq.flatten

    def detailUrl(slug: String) = s"$BaseUrl/kino/repertuar/$slug"
    SlotsToMovies.fold(slots, _.slug, s => Showtime(s.dateTime, Some(detailUrl(s.slug)), None, Nil),
      distinctBy = SlotsToMovies.byTime, order = SlotsToMovies.MovieOrder.asGrouped) { (slug, group, showtimes) =>
        val primary = group.first
        val meta    = UjazdowskiClient.parseMeta(primary.meta.getOrElse(""))
        CinemaMovie(
          movie     = Movie(title = primary.title, runtimeMinutes = meta.runtime, releaseYear = meta.year,
                            countries = meta.countries, rawTitle = UjazdowskiClient.programmeHeading(primary.title, primary.meta)),
          cinema    = cinema,
          posterUrl = group.flatMap(_.poster).headOption,
          filmUrl   = Some(detailUrl(slug)),
          director  = meta.director,
          showtimes = showtimes
        )
    }
  }

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's film-page URL. Only the synopsis + bracketed original title come
   *  from the detail page (the meta line on the listing supplies everything
   *  else) — and, for a programme of several films ([[UjazdowskiClient.programmeOf]]),
   *  their directors, the card crediting none. None on fetch failure so the task
   *  stays stale and is retried.
   *
   *  A durable 404/410 escapes rather than folding into None, so a page that is
   *  gone for good gets stamped instead of retried every tick — see [[DetailFetchOutcome]]. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.document(http, ref).map { document =>
      FilmDetail(
        // Some descriptions embed a source/related link as plain-text URL; strip
        // it so the synopsis stays prose-only. cleanSynopsis also keeps the
        // <p>/<br> paragraph structure (SynopsisProse.blockText).
        synopsis      = Option(document.selectFirst("div.body.max-w")).map(SynopsisProse.cleanSynopsis(_)).filter(_.length > 20),
        originalTitle = UjazdowskiClient.originalTitleOf(document),
        director      = UjazdowskiClient.programmeOf(document).map(_.director).distinct,
        trailerUrl    = Option(document.selectFirst("div.video-youtube iframe[src]")).map(_.attr("src").trim)
                          .map(src => if src.startsWith("//") then s"https:$src" else src).flatMap(ScraperParse.canonicalTrailer),
        // the "Język" list's "napisy polskie" entry bills the Polish subtitles
        format        = if document.select("div.attr-value-info.event-info li p").asScala
                              .exists(_.text.trim.equalsIgnoreCase("napisy polskie")) then List("NAP") else Nil
      )
    }

  private def parseDay(html: String, date: java.time.LocalDate): Seq[RawSlot] =
    Jsoup.parse(html).select("a.event-list-day-box").asScala.toSeq.flatMap { a =>
      val slug  = SlugPat.findFirstMatchIn(a.attr("href")).map(_.group(1).nn) // `.nn`: the group is mandatory
      val title = Option(a.selectFirst(".title em")).orElse(Option(a.selectFirst(".title"))).map(_.text.trim).filter(_.nonEmpty)
      val time  = Option(a.selectFirst(".hours")).map(_.text.trim)
                    .flatMap(ScrapeClock.parseHHmm)
      for  s <- slug; t <- title; tm <- time  yield {
        val meta   = Option(a.selectFirst(".fs-20.max-w")).map(_.text.trim).filter(_.nonEmpty)
        val poster = Option(a.selectFirst("img[src]")).flatMap(ScrapeImages.largestImageSource)
                       .map(ScraperParse.onSite(BaseUrl))
        RawSlot(s, t, date.atTime(tm), meta, poster)
      }
    }
}

object UjazdowskiClient {

  // "[Original Title], reż. Director, Country1/ Country2 YEAR, RUNTIME'"
  private val MetaPat = """reż\.\s*(.+?),\s*(.+?)\s+((?:19|20)\d{2}),\s*(\d+)['’]""".r
  // The film page's header renders that meta with the original title bracketed
  // (`<i class="finterp">[</i><em>…</em>…`), so jsoup's text reads "[Orig], …".
  // Polish films omit the bracket, so this is `None` for them.
  private val OrigTitlePat = """^\s*\[(.+?)\]""".r

  /** The bracketed original title from the film-page header meta, e.g.
   *  "[Da hong deng long gao gao gua], reż. …" → "Da hong deng long gao gao gua". */
  def originalTitleOf(document: org.jsoup.nodes.Document): Option[String] =
    Option(document.selectFirst("div.event-content-header div.fs-20.max-w")).map(_.text.trim)
      .flatMap(s => OrigTitlePat.findFirstMatchIn(s).map(_.group(1).nn.trim)).filter(_.nonEmpty) // `.nn`: the group is mandatory

  final case class Meta(director: Seq[String], countries: Seq[String], year: Option[Int], runtime: Option[Int])

  /** One film of a programme page's "Program" list. */
  final case class ProgrammeFilm(title: String, director: String, year: Int, runtime: Int)

  // "MIX, reż. Klaudia Szott, 2026, 24'" — a programme entry's title, director, year and running time
  private val ProgrammeEntryPat = """^(.+?),\s*reż\.\s*(.+?),\s*((?:19|20)\d{2}),\s*(\d+)['’]""".r

  /** The films a page's "Program" list bills, when it bills two or more — a block of shorts ("Obcy w domu":
   *  MIX, Kontrewers, Dziwnie być człowiekiem); empty for a film's own page. */
  def programmeOf(document: org.jsoup.nodes.Document): Seq[ProgrammeFilm] = {
    val films = document.select("div.event-info li p").asScala.toSeq.map(_.text.trim).collect {
      case ProgrammeEntryPat(title, director, year, runtime) => ProgrammeFilm(title.nn.trim, director.nn.trim, year.nn.toInt, runtime.nn.toInt) // `.nn`: the pattern's groups bound here are mandatory
    }
    if films.sizeIs >= 2 then films else Nil
  }

  /** The card's whole heading — its name and the subtitle under it — when the subtitle bills a programme of films
   *  rather than a film's credits ("Obcy w domu | Blok filmów krótkometrażowych"): the listing's raw title, where the
   *  identity's multi-film bill guard ([[services.identity.measures.MultiFilmBill]]) reads it. `None` for a film's card. */
  def programmeHeading(title: String, meta: Option[String]): Option[String] =
    meta.filter(line => MetaPat.findFirstIn(line).isEmpty).map(line => s"$title | $line")
      .filter(heading => services.identity.measures.MultiFilmBill.marker(Seq(heading)).isDefined)

  def parseMeta(s: String): Meta =
    MetaPat.findFirstMatchIn(s) match {
      case Some(m) => Meta(
        director  = ScraperParse.commaItems(m.group(1).nn), // `.nn`: the group is mandatory
        countries = m.group(2).nn.split("[,/]").map(_.trim).filter(_.nonEmpty).toSeq, // `.nn`: the group is mandatory
        year      = Some(m.group(3).nn.toInt), // `.nn`: the group is mandatory
        runtime   = Some(m.group(4).nn.toInt) // `.nn`: the group is mandatory
      )
      case None => Meta(Seq.empty, Seq.empty, None, None)
    }
}
