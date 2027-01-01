package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import models.CountryNames
import org.jsoup.Jsoup
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeRuntime, ScraperParse}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail}
import services.titles.rules.TitleRuleKey
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

/**
 * Kino Apollo (kinoapollo.pl/kino) — a small Poznań cinema running on WordPress +
 * Elementor + Jet Engine. There's no public JSON/REST endpoint, so we scrape the
 * single repertoire page. Each screening is rendered twice (desktop & mobile
 * variants are both in the DOM); we deduplicate by ticketing URL.
 *
 * Two-phase fetch: the repertoire page yields one row per (film, showtime) with
 * title, time, poster, and the per-film detail-page URL. The detail page is
 * then fetched per unique film for the metadata the listing doesn't expose —
 * runtime (`Czas trwania: NN min.`), synopsis (text-editor body paragraphs),
 * director (`Reżyseria: <a>name</a>`, modern films only), cast (`Obsada:` for
 * modern films / `obsada/cast:` for the Wajda cycle layout). Without the
 * detail-page step every Apollo row had `runtimeMinutes = None` and the row
 * couldn't go into `requireRuntime` in the integration spec.
 *
 * Layout (within one event block on the listing):
 *   1. Day heading (`dd.mm.yyyy` + a Polish weekday) precedes the block
 *   2. Time link  — `<a href=".../event/view/id/N"><span>HH:MM</span>`
 *   3. Title      — `itemprop="name"` div with the film name
 *   4. "Kup bilet" button (same booking URL as the time link)
 *   5. Synopsis   — a `jet-listing-dynamic-field__content` block of paragraphs
 *   6. "Czytaj opis" link — `<a href="kinoapollo.pl/kino/<slug>/">` → detail page
 *   7. Poster     — `<img>` to a WordPress media URL
 */
class KinoApolloClient(http: HttpFetch, titles: TitleNormalizer
) extends CinemaScraper with DetailEnricher {


  val cinema: Cinema = KinoApollo
  // Production redirects from /kino to /kino/ — request the canonical-shaped URL
  // directly. The FakeHttpFetch can't traverse a trailing slash to a file.
  private val PageUrl = "https://kinoapollo.pl/kino"

  // Every Jet-Engine dynamic link to the ticketing site has a label span. The
  // time link's label is `HH:MM`; the same event also renders a "Kup bilet"
  // button pointing to the same URL. The film title sits *between* those two
  // anchors inside the event's card — that's our anchor pair for the title.
  private val EventLinkPat = """<a href="(https://bilety\.kinoapollo\.pl/event/view/id/\d+)"[^>]*>\s*<span class="jet-listing-dynamic-link__label">([^<]+)</span>""".r
  // `itemprop="name"` wrapper for the film title.
  // (?s) so `.*?` crosses newlines — the wrapper and the inner content div sit
  // on separate lines.
  private val TitlePat     = """(?s)itemprop="name"[^>]*>.*?jet-listing-dynamic-field__content[^>]*>([^<]+)</div>""".r
  // Day heading content (just the date — the weekday text is in a sibling field).
  private val DatePat      = """jet-listing-dynamic-field__content[^>]*>(\d{1,2}\.\d{1,2}\.\d{4})</div>""".r
  // WordPress media poster URL.
  private val PosterPat    = """https://kinoapollo\.pl/wp-content/uploads/\d{4}/\d{2}/[^\s'"\)]+\.(?:jpg|jpeg|png)""".r
  private val TimeOnlyPat  = rx"""^${ScrapeClock.ClockText}$$"""
  // Per-event detail-page anchor — the "Czytaj opis" button next to each
  // screening. Excludes feed / page archive URLs which use the same /kino/
  // prefix but don't correspond to a film. Slug never contains a slash.
  private val DetailLinkPat = """<a href="(https://kinoapollo\.pl/kino/[^"/]+/)"[^>]*>\s*<span class="jet-listing-dynamic-link__label">Czytaj opis</span>""".r

  // ── Detail-page patterns ──────────────────────────────────────────────────
  //
  // Two runtime formats: modern films use `Czas trwania: NN min.`; Wajda
  // cycle uses `Czas trwania: /running time: NN'` (apostrophe / U+2019 minute
  // mark instead of "min"). Both share the same span prefix.
  private val RuntimePat   = """Czas trwania:\s*</span>[^0-9]*(\d+)\s*(?:min|['’])""".r
  // Apollo's `Producent:` field carries two different things depending on
  // page layout:
  //   - Modern films (Drzewo Magii): `Producent:</span> Francja, USA, … | 2026`
  //   - Wajda cycle: `Producent:</span> Zespół Autorów Filmowych „Kadr"`
  // The second form is a *studio*, not countries. Resolve by splitting on
  // "," and only accepting the line as countries when every part is in
  // `CountryNames.Polish`.
  private val ProducentPat = """Producent:\s*</span>\s*([^<|]+)""".r
  // Director — only the modern-film layout exposes a structured `Reżyseria:`
  // line; Wajda cycle pages don't carry per-film director info (it's the
  // cycle's namesake). Anchor on `Reżyseria:` followed by an `<a>` wrapper.
  private val DirectorPat  = """Reżyseria:\s*<a[^>]*>([^<]+)""".r
  // Production year. Apollo's `Producent:` value comes in three shapes:
  //   - `Francja, USA, Wielka Brytania | 2026`              (countries | year)
  //   - `reżyseria Paolo Genovese, Włochy 2025`             (… country year)
  //   - `Zespół Autorów Filmowych „Kadr” | Produced by: …`  (studio, NO year)
  // Capture the whole value up to the next tag, then take the last in-range
  // 4-digit run within it: the studio forms carry none, so they yield None.
  private val ProducentValuePat = """Producent:\s*</span>\s*([^<]+)""".r
  // Original/foreign title — `Oryginalny tytuł: THE MAGIC FARAWAY TREE<br />`,
  // modern-film layout only (Wajda-cycle pages omit it). A useful TMDB-search
  // hint when the Polish display title doesn't match TMDB's record.
  private val OriginalTitlePat = """Oryginalny tytuł:\s*([^<]+)""".r
  // Cast — two layouts:
  //   - Modern films:  `Obsada: <a>name1, name2, …</a>`
  //   - Wajda cycle:   `<strong>obsada/cast:</strong> name1, name2, …`
  // Both end at the first subsequent `<` (closing tag, line break, …).
  private val CastPat      = """(?:>\s*Obsada:\s*<a[^>]*>|<strong>obsada/cast:</strong>\s*)([^<]+)""".r
  // YouTube trailer URL — Apollo's video widget embeds the trailer via an
  // Elementor button block whose `data-settings="..."` attribute contains
  // a JSON object with `youtube_url`. The whole attribute is HTML-escaped
  // (`&quot;` for `"`) and the URL's slashes are JSON-escaped (`\/`).
  // Captured form: `youtube_url&quot;:&quot;http:\/\/youtube.com\/...&quot;`.
  private val YouTubeUrlPat = """youtube_url&quot;:&quot;([^"&]+)&quot;""".r
  // Apollo's modern-film layout sometimes prefixes a "Uwagi:" ("Notes:") line
  // with `Gatunek: <comma list>`. Wajda-cycle pages omit it. Captured form:
  // `Uwagi:</span> Gatunek: Familijny, Przygodowy <next-html>`. Stops at the
  // first subsequent `<` so the line break / inline tag bounds the genre list.
  private val GenrePat      = """(?i)Gatunek:\s*([^<|]+)""".r

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(PageUrl, "https://bilety.kinoapollo.pl")
  override def sourceUrl: Option[String] = Some(PageUrl)

  def fetch()(using ListingLedger): Seq[CinemaMovie] = parseHtml(HttpRead.page(http, PageUrl))

  override val detailGroup: String = "kino-apollo"

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl. None on a fetch failure so the task stays stale and is
   *  retried by the next scrape rather than recording an empty result as fresh.
   *
   *  A durable 404/410 escapes rather than folding into None, so a page that is
   *  gone for good gets stamped instead of retried every tick — see [[DetailFetchOutcome]]. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(http, ref).map { html =>
      val m = parseDetail(html)
      FilmDetail(
        synopsis       = m.synopsis,
        cast           = m.cast,
        director       = m.director,
        runtimeMinutes = m.runtime,
        releaseYear    = m.year,
        originalTitle  = m.originalTitle,
        countries      = m.countries,
        genres         = m.genres,
        trailerUrl     = m.trailerUrl
      )
    }

  case class DetailMeta(
    runtime:       Option[Int],
    synopsis:      Option[String],
    director:      Seq[String],
    cast:          Seq[String],
    year:          Option[Int],
    originalTitle: Option[String],
    countries:     Seq[String],
    genres:        Seq[String],
    trailerUrl:    Option[String]
  )

  def parseDetail(html: String): DetailMeta = {
    val document = Jsoup.parse(html)
    // The page's own metadata sits inside its first text-editor widget. Apollo
    // detail pages also render "related screenings" listings further down via
    // a `jet-listing-grid` widget — those repeat every other current film's
    // metadata, including `Reżyseria: …` and `Obsada: …` for unrelated films.
    // Scoping director / cast / synopsis extraction to the page's first
    // text-editor body keeps that bleed out of the result. (Runtime is in a
    // sibling heading widget, not the text-editor — scan the full page for
    // that one.)
    val firstEditorHtml = Option(document.select("div.elementor-widget-text-editor div.elementor-widget-container").first()).map(_.html())
    def inFirstEditor(pattern: scala.util.matching.Regex): Option[String] =
      firstEditorHtml.flatMap(pattern.findFirstMatchIn).map(_.group(1).nn) // `.nn`: the group is mandatory
    DetailMeta(
      runtime       = parseRuntime(html),
      synopsis      = parseSynopsis(html),
      director      = inFirstEditor(DirectorPat).toSeq.flatMap(ScraperParse.commaItems),
      cast          = inFirstEditor(CastPat).toSeq.flatMap(ScraperParse.commaItems),
      year          = parseYear(html),
      originalTitle = inFirstEditor(OriginalTitlePat).map(_.trim).filter(_.nonEmpty),
      countries     = parseCountries(html),
      genres        = parseGenres(html),
      trailerUrl    = parseTrailer(html)
    )
  }

  /** Production year from the `Producent:` line — the last 4-digit year token in
   *  its value. None for the studio layout (`… | Produced by: …`), which carries
   *  no year. */
  def parseYear(html: String): Option[Int] =
    ProducentValuePat.findFirstMatchIn(html).flatMap { m =>
      ScraperParse.YearToken.findAllIn(m.group(1).nn).map(_.toInt).toList.lastOption // `.nn`: the group is mandatory
    }

  /** Genres from the `Uwagi: Gatunek: <list>` line, when present. Returns
   *  the empty list for Wajda-cycle pages and other layouts that don't
   *  carry the marker. */
  def parseGenres(html: String): Seq[String] =
    GenrePat.findFirstMatchIn(html).toSeq.flatMap(m => ScraperParse.commaItems(m.group(1).nn)) // `.nn`: the group is mandatory

  /** YouTube trailer URL from the Elementor button block. Returns the
   *  canonical `youtube.com/watch?v=ID` form when the captured URL parses
   *  as a YouTube video; otherwise None. */
  def parseTrailer(html: String): Option[String] =
    YouTubeUrlPat.findFirstMatchIn(html)
      .map(_.group(1).nn.replace("\\/", "/")) // `.nn`: the group is mandatory
      .flatMap(u => models.TrailerEmbed.youTubeId(u)
        .map(id => s"https://www.youtube.com/watch?v=$id"))

  // Producent: in the page header (a sibling heading widget — not inside the
  // first text-editor). Split on `,` and only commit to the values as
  // countries when every part is a recognised Polish country name; otherwise
  // the line is a studio ("Zespół Autorów Filmowych „Kadr"") and we leave
  // countries empty.
  def parseCountries(html: String): Seq[String] =
    ProducentPat.findFirstMatchIn(html).map { m =>
      ScraperParse.commaItems(m.group(1).nn.trim) // `.nn`: the group is mandatory
    }.filter(_.forall(CountryNames.isPolish)).getOrElse(Seq.empty)

  def parseRuntime(html: String): Option[Int] =
    RuntimePat.findFirstMatchIn(html).flatMap(m => m.group(1).nn.toIntOption) // `.nn`: the group is mandatory
      .filter(ScrapeRuntime.isFeatureLength)

  // Take the page's first text-editor widget body (where Apollo puts the
  // synopsis), pull its paragraphs in order, and drop any paragraph that
  // contains one of the structured-metadata markers — those land in
  // `director` / `cast` instead. The remaining paragraphs are joined with a
  // blank-line separator so the original paragraph boundaries survive the
  // formatter on the homepage card.
  private def parseSynopsis(html: String): Option[String] = {
    val document = Jsoup.parse(html)
    Option(document.select("div.elementor-widget-text-editor div.elementor-widget-container").first()).flatMap { firstEditor =>
      val paragraphs = firstEditor.select("p").iterator().asScala
        .map(_.text().trim)
        .filter(_.nonEmpty)
        .filterNot(isMetadataParagraph)
        .toList
      Some(paragraphs.mkString("\n\n")).filter(_.nonEmpty)
    }
  }

  // Markers that identify a "metadata" paragraph — the structured credits
  // block (modern-film layout) or the bilingual scenariusz/obsada block
  // (Wajda cycle layout). Those land in `director` / `cast` via their own
  // regexes; including them in `synopsis` would duplicate the values and
  // pollute the body text.
  private val MetadataMarkers = Seq(
    "Reżyseria:", "Obsada:", "Oryginalny tytuł:",
    "scenariusz/written by:", "obsada/cast:"
  )

  private def isMetadataParagraph(text: String): Boolean =
    MetadataMarkers.exists(text.contains)

  def parseHtml(html: String): Seq[CinemaMovie] = {
    val marks  = new PageMarks(html)
    val events = marks.links.groupBy(_.url).toSeq.flatMap { case (url, occurrences) => marks.screening(url, occurrences) }

    SlotsToMovies.fold(events, _.title, r => Showtime(r.dateTime, Some(r.bookingUrl)), distinctBy = SlotsToMovies.keepEvery) {
      (title, rows, showtimes) =>
        val sorted = rows.sortBy(_.dateTime)
        CinemaMovie(
          movie     = Movie(title, rawTitle = sorted.map(_.rawTitle).headOption),
          cinema    = KinoApollo,
          posterUrl = sorted.flatMap(_.posterUrl).headOption,
          filmUrl   = pickFilmUrl(sorted.flatMap(_.detailUrl)),
          showtimes = showtimes
        )
    }
  }

  /** The page's anchors, titles, dates and detail links, each at its offset in the page: a card is read off the
   *  marks between its anchors. */
  private final class PageMarks(html: String) {
    val links: List[LinkOccurrence] = EventLinkPat.findAllMatchIn(html)
      .map(m => LinkOccurrence(m.start, m.group(1).nn, m.group(2).nn)).toList // `.nn`: the groups read here are mandatory
    private val dates       = DatePat.findAllMatchIn(html).map(m => (m.start, m.group(1).nn)).toVector // `.nn`: the group is mandatory
    private val dateOffsets = dates.map(_._1)

    /** The text of the last date mark lying before `offset`: the insertion point of `offset` among the date marks' offsets, less one (a date mark
     *  never starts where an anchor does). */
    private def dateBefore(offset: Int): Option[String] = dates.lift(dateOffsets.search(offset).insertionPoint - 1).map(_._2)

    /** The first group of `pattern`'s first match lying within html[from, until). */
    private def firstIn(pattern: scala.util.matching.Regex, from: Int, until: Int): Option[String] = {
      val matcher = pattern.pattern.matcher(html).region(from, until)
      Option.when(matcher.find())(matcher.group(1).nn) // `.nn`: the group is mandatory
    }

    /** One event's screening off its anchors. Each event renders four anchors on the page (desktop time + desktop
     *  "Kup bilet" + same pair for mobile): the first pair counts, and the title that falls between the time anchor
     *  and its "Kup bilet" sibling belongs to that event. The "Czytaj opis" detail link sits just past the
     *  "Kup bilet" button inside the same card. */
    def screening(url: String, occurrences: Seq[LinkOccurrence]): Option[ScreeningRow] = {
      val sorted   = occurrences.sortBy(_.offset)
      val fromTime = sorted.dropWhile(o => !TimeOnlyPat.matches(o.label))
      for
        timeOcc <- fromTime.headOption
        kupOcc  <- fromTime.find(o => !TimeOnlyPat.matches(o.label))
        date    <- dateBefore(timeOcc.offset)
        title   <- firstIn(TitlePat, timeOcc.offset, kupOcc.offset).map(_.trim)
        dt      <- ScrapeDates.parseDateTime(s"$date ${timeOcc.label}")
      yield {
        val cardEnd = sorted.lastOption.map(_.offset + 200).getOrElse(kupOcc.offset)
        val poster  = pickPoster(PosterPat.findAllIn(html.substring(timeOcc.offset, cardEnd)).toSeq)
        val detail  = firstIn(DetailLinkPat, kupOcc.offset, html.length)
        ScreeningRow(url, dt, cleanTitle(title), title, poster, detail)
      }
    }
  }

  // Detail-URL slugs for the decorated variants (pre-premiere /
  // children's-day) point at separate WordPress pages from the canonical
  // film. After `cleanTitle` merges them into one Movie, prefer the
  // detail URL that ISN'T one of these variants so `filmUrl` stays the
  // canonical slug. Mirrors the title-cleanup tokens above.
  private val NonCanonicalSlugTokens = Seq("-seans-przedpremierowy", "dzien-dziecka-w-apollo-")

  private def pickFilmUrl(candidates: Seq[String]): Option[String] =
    candidates.find(url => !NonCanonicalSlugTokens.exists(url.contains))
      .orElse(candidates.headOption)

  // Strip event/promo decoration so the same film with a "seans przedpremierowy"
  // (pre-premiere) screening or a "DZIEŃ DZIECKA W APOLLO - ..." (children's-day
  // banner) screening collapses into the same Movie as the regular run. Without
  // this, those decorated rows can't be enriched — TMDB's title search returns
  // nothing for the decorated string and the row stays at tmdbId=None.
  // The decoration strip now lives in the editable "kino-apollo" rules
  // (TitleRules); this delegates so the day-page dedup grouping still
  // collapses decorated variants onto the bare film.
  def cleanTitle(title: String): String =
    titles.cinemaClean(TitleRuleKey("kino-apollo"), title)

  // WordPress generates many size variants for each poster (e.g.
  // `..._plakat-200x300.jpg`, `..._plakat-683x1024.jpg`, `..._plakat-scaled.jpg`,
  // `..._plakat.jpg`). Pick the largest by height: scaled/no-suffix beat sized,
  // sized are ranked by height number.
  private val SizedVariant = """-(\d+)x(\d+)\.[A-Za-z]+$""".r

  private def pickPoster(urls: Seq[String]): Option[String] = urls.distinct.maxByOption(posterRank)

  def posterRank(url: String): Int =
    SizedVariant.findFirstMatchIn(url).map(_.group(2).nn.toInt).getOrElse { // `.nn`: the group is mandatory
      if url.contains("-scaled.") then 99999  // "-scaled" is the original full-size
      else 99998                              // the unsuffixed original: `PosterPat` only reads image files
    }

  private case class LinkOccurrence(offset: Int, url: String, label: String)

  private case class ScreeningRow(
    bookingUrl: String,
    dateTime:   LocalDateTime,
    title:      String,
    rawTitle:   String,
    posterUrl:  Option[String],
    detailUrl:  Option[String]
  )
}
