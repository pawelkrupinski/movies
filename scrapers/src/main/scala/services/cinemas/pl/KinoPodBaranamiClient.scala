package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScraperParse}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{SingleSiteScraper, DetailEnricher, DetailFetchOutcome, FilmDetail}
import tools.{HttpFetch, HttpRead}
import services.cinemas.common.ScrapeRuntime

/**
 * Kino Pod Baranami (Kraków) — historic arthouse cinema on Rynek Główny.
 * The cinema publishes a self-hosted PHP repertoire at `/repertuar.php`
 * (ISO-8859-2 encoded), listing the full week's schedule on one page.
 *
 * Structure of the page:
 *   - `p.rep_date` — a day header: "Niedziela 7 czerwca // Sunday, June 7".
 *     Contains the day-of-month and a Polish genitive month name; the year is
 *     absent and must be inferred from the current date.
 *   - `ul.program_list > li` — one film entry per `<li>`. Each entry holds:
 *       - `a[href^="film.php"]` — the film title (anchor text) and cinema-relative
 *         film URL.
 *       - `span > a[href^="/rezerwacja_start.php?event_id="]` — one or more
 *         screening time links, with the time as the anchor text (`HH:MM`) and
 *         the booking URL as the href. The `onclick` on each link encodes the
 *         date and time as positional arguments but we read the time directly
 *         from the anchor text.
 *
 * A single `<li>` can carry several screening times across the same day,
 * each as a separate `<a>` inside the `<span>`. The parser emits one
 * `RawSlot` per time × date.
 */
class KinoPodBaranamiClient(
  http:             HttpFetch,
  override val cinema: Cinema,
  today:            => LocalDate
) extends SingleSiteScraper with DetailEnricher {

  import KinoPodBaranamiClient._

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val html  = HttpRead.pageBytes(http, RepertoireUrl)
    val str   = new String(html, "ISO-8859-2")
    val slots = parseDocument(str, today)

    // One CinemaMovie per (title, film.php?film_id=): a film's subtitled/dubbed
    // editions are separate `film_id` entries whose titles differ only by a
    // "(Napisy PL)"/"(Dubbing PL)" tag. The shared FormatTags at ingest peels that
    // tag (into each showing's format badge) and folds the editions onto one film
    // — no per-client stripping/merging here.
    SlotsToMovies.fold(slots, s => (s.title, s.filmUrl), s => Showtime(s.dateTime, s.bookingUrl)) { case ((title, filmUrl), group, showtimes) =>
      CinemaMovie(
        movie     = Movie(title, originalTitle = group.flatMap(_.originalTitle).headOption),
        cinema    = cinema,
        filmUrl   = filmUrl,
        showtimes = showtimes
      )
    }
  }

  // The listing already carries an originalTitle hint (the anchor `title=` attr)
  // and the language tag per screening, so the film resolves immediately from the
  // listing; the detail page only adds display enrichment (synopsis / cast /
  // director / runtime / poster), merged in asynchronously by the EnrichDetails
  // task rather than fetched on the scrape thread.
  override val detailGroup: String = "kino-pod-baranami"
  override def defersTmdbResolution: Boolean = false

  /** Deferred per-film detail — the EnrichDetails task calls this with the slot's
   *  `filmUrl` (`film.php?film_id=…`). The page is ISO-8859-2 like the listing.
   *  None when nothing useful parsed, so the task stays stale and retries rather
   *  than recording an empty result as fresh. NB: the page also carries a `ul.when`
   *  screening list, but we read ONLY the static fields — showings stay sourced
   *  (live) from the listing, which keeps this fetch safely deferrable/cacheable.
   *
   *  A durable 404/410 escapes rather than folding into None, so a page that is
   *  gone for good gets stamped instead of retried every tick — see [[DetailFetchOutcome]].
   *
   *  A page that LOADED is a detail even when it carries no fields. Filtering the
   *  empty ones out folded them into `Failed`, which is never stamped — so
   *  `DueWindow.isDue` stayed true and `DetailReaper` re-enqueued the film every
   *  tick, forever (Kino Bulgarska: 1,438 failures to 56 successes in 24h on one
   *  film). An empty `FilmDetail` merges as a no-op, so keeping it costs nothing
   *  and stamps the film back onto the normal refresh window. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.transientToNone(HttpRead.pageBytes(http, ref))
      .map(bytes => parseDetail(new String(bytes, "ISO-8859-2")))
}

object KinoPodBaranamiClient {

  val BaseUrl       = "https://kinopodbaranami.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar.php"

  // "(SMAK)" is Kino Pod Baranami's discussion-club programme tag ("Seans z
  // dyskusją"), appended to the film title for those screenings. It is not part
  // of the film's name: left in, "Dzień objawienia (SMAK)" sanitizes to a
  // different merge key (`_id` = sanitize(title)|year) and forks the film into a
  // separate one-cinema record. Strip only this exact label — other trailing
  // parentheticals here are genuine English original titles ("(The Promised
  // Land)") that must be preserved.
  private val ProgrammeLabelSuffix = """\s*\(SMAK\)\s*$""".r

  private[cinemas] def stripProgrammeLabel(title: String): String =
    ProgrammeLabelSuffix.replaceAllIn(title, "").trim

  private[cinemas] case class RawSlot(
    title:         String,
    originalTitle: Option[String],
    filmUrl:       Option[String],
    dateTime:      LocalDateTime,
    bookingUrl:    Option[String]
  )

  private[cinemas] def parseDocument(html: String, today: LocalDate): Seq[RawSlot] =
    ScrapeDates.underDayHeaders(Jsoup.parse(html).select("p.rep_date, ul.program_list").asScala) {
      // "Niedziela 7 czerwca // Sunday, June 7"
      case p if p.tagName == "p" => ScrapeDates.parseDayMonth(p.text.trim).flatMap(ScrapeDates.upcomingDate(_, today))
    }((list, date) => list.select("li").asScala.flatMap(slotsOf(_, date)))

  private def slotsOf(li: Element, date: LocalDate): Seq[RawSlot] = {
    val titleAnchor = Option(li.selectFirst("a[href^=\"film.php\"]"))
    // The trailing "(Napisy PL)"/"(Dubbing PL)" language tag is peeled by
    // the shared FormatTags at ingest; here we only drop the "(SMAK)"
    // discussion-club label (not a format word) so it doesn't fork the row.
    val title       = titleAnchor.map(a => stripProgrammeLabel(a.text.trim)).filter(_.nonEmpty).getOrElse("")
    val filmUrl     = titleAnchor.map(a => s"$BaseUrl/${a.attr("href").trim}").filter(_.nonEmpty)
    // The anchor's `title=` attribute carries the film's original
    // (usually international/English) title — "Gourou" for "Guru",
    // "Fight Club" for "Podziemny krąg". The cinema exposes it for
    // every film; we keep it (when it actually differs from the
    // displayed Polish title) as a TMDB-search hint, which lets a
    // same-Polish-title film resolve to the right TMDB entry instead
    // of an arrival-order-dependent guess between same-title candidates.
    val originalTitle = titleAnchor.map(_.attr("title").trim)
      .filter(_.nonEmpty).filterNot(_.equalsIgnoreCase(title))
    // One or more time links inside <span>
    if (title.isEmpty) Seq.empty
    else li.select("span a[href^=\"/rezerwacja_start.php\"]").asScala.toSeq.flatMap { a =>
      val bookingUrl = Some(a.attr("href").trim).filter(_.nonEmpty)
        .map(h => if (h.startsWith("http")) h else s"$BaseUrl$h")
      ScrapeClock.parseHHmm(a.text.trim).map(t => RawSlot(title, originalTitle, filmUrl, LocalDateTime.of(date, t), bookingUrl))
    }
  }

  /** Parse a `film.php?film_id=…` detail page into a [[FilmDetail]]. The static
   *  film facts sit in `<strong>label:</strong> value<br>` pairs inside
   *  `div.indent`; the synopsis prose is the `<p>` after the film `<table>`; the
   *  poster is the full-size image the thumbnail links to. The page's own
   *  screening list (`ul.when`) is deliberately ignored — showings come from the
   *  live listing. */
  private[cinemas] def parseDetail(html: String): FilmDetail = {
    val doc    = Jsoup.parse(html)
    val fields = Option(doc.selectFirst("div.indent")).map(ScraperParse.strongLabeledFields).getOrElse(Map.empty)
    def people(label: String): Seq[String] =
      fields.get(label).toSeq.flatMap(ScraperParse.commaItems)
    val runtime = fields.get("czas trwania").flatMap(ScrapeRuntime.firstNumberIn).filter(_ > 0)
    val (countries, prodYear) = fields.get("produkcja").map(ScraperParse.productionMeta).getOrElse((Seq.empty, None))
    val premieraYear = fields.get("premiera").flatMap(ScraperParse.yearIn)
    val synopsis = Option(doc.selectFirst("div#column_wide div.bot > p"))
      .map(p => SynopsisProse.cleanSynopsis(p, "div")).filter(_.length > 20)
    val poster = Option(doc.selectFirst("td[width=130] a[href]")).map(_.attr("href").trim)
      .filter(_.nonEmpty).map(ScraperParse.onSite(BaseUrl))
    FilmDetail(
      synopsis       = synopsis,
      cast           = people("aktorzy"),
      director       = people("reżyseria"),
      runtimeMinutes = runtime,
      releaseYear    = prodYear.orElse(premieraYear),
      originalTitle  = fields.get("tytuł oryginalny").filter(_.nonEmpty),
      countries      = countries,
      posterUrl      = poster,
      trailerUrl     = doc.select("iframe[src*=youtube]").asScala.headOption.map(_.attr("src").trim)
                         .flatMap(ScraperParse.canonicalTrailer)
    )
  }
}
