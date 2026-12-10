package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import models.CountryNames
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{ListingLedger, ScraperParse, SynopsisProse}
import services.cinemas.common.{SingleSiteScraper, DetailEnricher, DetailFetchOutcome, FilmDetail}
import services.titles.rules.TitleRuleKey
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}

class KinoPalacoweClient(http: HttpFetch, titles: TitleNormalizer
) extends SingleSiteScraper with DetailEnricher {

  val cinema: Cinema = KinoPalacowe
  private val BaseUrl = "https://kinopalacowe.pl"
  private val ApiBase = s"$BaseUrl/public/api/calendar/?widgetHash=widget_17943"

  // Each film page carries a single one-liner like
  //   "reż. David Fincher, Niemcy, USA 1999, 139'"
  // or with co-directors / year glued to country / typographic apostrophe:
  //   "reż. Grzegorz Wacławek, Marta Szymańska, Polska 2025, 88'"
  //   "reż. Mascha Schilinski, Niemcy2025, 149'"
  //   "reż. Luis Buñuel, Francja, Włochy 1967, 101’"
  //   "reż. Mamoru Hosoda, Japonia 2009. 114'"   ← period instead of comma
  // The 19xx/20xx year anchor + trailing `\d+'` pin down the end so a 4-digit
  // CSRF-token suffix elsewhere on the page can't masquerade as the year/runtime.
  private val MetaPat = """reż\.\s+([^<]+?)\s*(19\d{2}|20\d{2})\s*[,.]\s*(\d+)['’]""".r.unanchored

  // Trailer link — Pałacowe embeds the YouTube watch URL in the film page's
  // gallery: `<a class="gallery__movie ..." href="https://www.youtube.com/watch?v=…">`.
  // Other unrelated YouTube channel links also appear on the page (banner,
  // footer); the gallery class is what distinguishes the trailer's anchor.
  private val TrailerPat = """<a[^>]*class="gallery__movie[^"]*"[^>]*href="(https?://(?:www\.)?(?:youtube\.com|youtu\.be|player\.vimeo\.com|vimeo\.com)/[^"]+)"""".r

  // Some film pages — notably the "Kino bez barier" accessible screenings —
  // tack a genre onto the metadata blob, in two shapes:
  //   "… Kraje produkcji: USA. Gatunek: krótkometrażowy.<br>"  (colon)
  //   "… Kraj produkcji: Francja. Gatunek animowany.<br>"       (adjective, no colon)
  // Captured up to the first `.`/`<` that closes the sentence; comma-split so a
  // future multi-genre list still parses. Pałacowe's values are lowercase, so
  // they're title-cased to match the genres TMDB / Filmweb / Apollo contribute.
  private val GenrePat = """(?i)Gatunek:?\s+([^.<|]+)""".r

  // Runtime stated in prose in the listing `lead`, used when the JSON carries no
  // numeric `duration` (e.g. "Kino bez barier" accessibility screenings):
  //   "Czas trwania: 1 godzina i 56 minut"  → 116
  //   "Czas trwania: 95 minut"              → 95
  // Polish word-forms (godzina/godziny/godzin, minuta/minuty/minut) covered by
  // the `\w*` suffix; either part may be absent.
  private val ProseDurationPat =
    """(?i)Czas trwania:\s*(?:(\d+)\s*godzin\w*)?\s*(?:i\s*)?(?:(\d+)\s*minut\w*)?""".r
  private def runtimeFromProse(text: String): Option[Int] =
    ProseDurationPat.findFirstMatchIn(text).flatMap { m =>
      val hours = Option(m.group(1)).flatMap(s => s.toIntOption).getOrElse(0)
      val mins  = Option(m.group(2)).flatMap(s => s.toIntOption).getOrElse(0)
      Some(hours * 60 + mins).filter(n => n >= 30 && n <= 300)
    }

  // The film page's description (`div.photoAndText__text[data-text]`) runs: the film's prose, its credits line
  // ("NIKT NIE WIE, reż. Hirokazu Koreeda, Japonia 2004, 141'", or with no year and the rule glued on: "OPĘTANIE,
  // reż. Andrzej Żuławski, Francja, RFN, 127'--"), a "--" rule, then the hall, tickets and audience and the poster's
  // alt text. What follows the credits line is event notes (a premiere's guests, the hall), never the synopsis.
  private val CreditsLine = """,\s*reż\.\s""".r.unanchored
  // The lines around the prose that state no synopsis: the language and the facts an accessible screening lists
  // (its header "Film „Lalka”", "Czas trwania: …", "Kraj produkcji: …", "Gatunek: …", "Film dla osób powyżej 12 roku
  // życia.", "Treści wrażliwe: brak."), a box-office notice ("Seans w sobotę o g. 18 WYPRZEDANY. Bilety dostępne …").
  private val NoteLine =
    ("""(?i)^(?:język|wersja językowa|kategoria wiekowa|czas trwania|kraje? produkcji|gatunek|film dla osób|""" +
      """treści wrażliwe|bilety)\b|^Film [„"].{0,80}$|wyprzedan""").r.unanchored

  /** The film page's synopsis: its description's prose up to the credits line, the notes around it left out --
   *  as are the lines set in capitals, a festival strand ("NOWE KINO AZJI", "RETROSPEKTYWA: TSUI HARK") or the
   *  trigger-warning link ("TREŚCI WRAŻLIWE/TRIGGER WARNINGS"), and a bracketed alt text. None when nothing is left.
   *  The whole text: the listing's `lead` is a teaser of it the site always cuts at ~120 characters. */
  def pageSynopsis(html: String): Option[String] =
    Option(Jsoup.parse(html).selectFirst("div.photoAndText__text[data-text]")).map { description =>
      val lines = description.clone()
      // a <div> is a line of its own here (the credits line, the "--" rule), as a <p> or <br> is to blockText
      lines.select("div").asScala.foreach(_.after("<br>"))
      SynopsisProse.blockText(lines).replace('\u00a0', ' ').split("\n", -1).toSeq
        .takeWhile(line => !endsProse(plain(line)))
        .filterNot(line => isNote(plain(line)))
        .map(_.trim)
        .mkString("\n")
    }.map(text => SynopsisProse.normalizeBlocks(SynopsisProse.stripUrls(text))).filter(_.nonEmpty)

  /** A line's words, without blockText's emphasis markers. */
  private def plain(line: String): String = line.replace("*", "").trim

  private def endsProse(line: String): Boolean = line.startsWith("--") || CreditsLine.findFirstIn(line).isDefined

  private def isNote(line: String): Boolean =
    NoteLine.findFirstIn(line).isDefined ||
      (line.startsWith("[") && line.endsWith("]")) ||
      (line.exists(_.isLetter) && !line.exists(_.isLower))

  private case class FilmMeta(
    director:    Seq[String],
    countries:   Seq[String],
    releaseYear: Option[Int],
    runtime:     Option[Int],
    genres:      Seq[String],
    trailerUrl:  Option[String]
  )

  private val EmptyMeta = FilmMeta(Seq.empty, Seq.empty, None, None, Seq.empty, None)

  private def parseFilmMeta(html: String): Option[FilmMeta] = {
    val trailer = parseTrailer(html)
    val genres  = parseGenres(html)
    val metaFromLine =
    // Strip HTML first \u2014 the meta line is sometimes split across <span> tags
    //   "re\u017c. <span>Carla Sim\u00f3n, </span><span>Hiszpania 2025, 114'</span>"
    // which makes `[^<]+?` in MetaPat fail to cross the tag boundary. Also
    // normalise U+00A0 (non-breaking space) which Java's `\s` doesn't match.
    MetaPat.findFirstMatchIn(Jsoup.parse(html).text().replace("\u00a0", " ")).map { m =>
      val parts = m.group(1).trim.stripSuffix(",").trim
        .split(",").map(_.trim).filter(_.nonEmpty).toList
      val (countries, others) = parts.partition(CountryNames.isPolish)
      val (directorParts, countryParts) =
        if (countries.nonEmpty) (others, countries)
        // No known country matched — fall back to the simple "last chunk is the
        // country" rule so we still produce something for an exotic origin.
        else (parts.dropRight(1), parts.takeRight(1))
      FilmMeta(
        director    = directorParts.filter(_.nonEmpty),
        countries   = countryParts,
        releaseYear = m.group(2).toIntOption,
        runtime     = m.group(3).toIntOption.filter(n => n >= 30 && n <= 300),
        genres      = genres,
        trailerUrl  = trailer
      )
    }
    // The reż./year/runtime line is the primary signal, but a film page can
    // still carry a trailer and/or a genre without it (some pages truncate the
    // meta block). Surface a meta carrying whichever of those parsed so they
    // reach the cache anyway.
    metaFromLine.orElse(
      if (trailer.isDefined || genres.nonEmpty)
        Some(EmptyMeta.copy(genres = genres, trailerUrl = trailer))
      else None
    )
  }

  /** Genres from the `Gatunek[:] <list>` marker in the metadata blob, when
   *  present. Returns the empty list for the many pages that omit it. */
  def parseGenres(html: String): Seq[String] =
    GenrePat.findFirstMatchIn(html).toSeq.flatMap(m => ScraperParse.commaItems(m.group(1)))
      .map(tools.TextNormalization.titleCaseIfAllLower)

  /** Pałacowe trailer URL parsed from the film page's gallery anchor.
   *  Returns the canonical `youtube.com/watch?v=ID` form when the captured
   *  URL parses as a YouTube video; vimeo URLs (a few pages use them) are
   *  passed through unchanged for the view layer's TrailerEmbed to handle. */
  def parseTrailer(html: String): Option[String] =
    TrailerPat.findFirstMatchIn(html).map(_.group(1)).flatMap(ScraperParse.canonicalTrailer)

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = parseBare(fetchAllEntries())

  private def parseBare(entries: Seq[ScreeningEntry]): Seq[CinemaMovie] =
    SlotsToMovies.fold(entries, _.movieTitle, entry => Showtime(entry.dateTime, entry.bookingUrl, entry.room),
      distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.asGrouped) { (title, group, showtimes) =>
        val first = group.minBy(_.dateTime)
        CinemaMovie(
          movie     = Movie(title = title, runtimeMinutes = first.runtimeMinutes, rawTitle = Some(first.rawTitle)),
          cinema    = KinoPalacowe,
          posterUrl = first.posterUrl,
          filmUrl   = first.filmUrl,
          synopsisExcerpt = first.leadExcerpt,
          showtimes  = showtimes,
          trailerUrl = None
        )
    }

  override val detailGroup: String = "kino-palacowe"

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl. None on a fetch failure so the task stays stale and is
   *  retried by the next scrape rather than recording an empty result as fresh.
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
    DetailFetchOutcome.page(http, ref).map { html =>
      // A page with no parseable meta block still LOADED, so it is a detail of
      // whatever else it states rather than a failure — see the note above.
      val meta = parseFilmMeta(html).getOrElse(EmptyMeta)
      FilmDetail(
        synopsis       = pageSynopsis(html),
        director       = meta.director,
        runtimeMinutes = meta.runtime,
        releaseYear    = meta.releaseYear,
        countries      = meta.countries,
        genres         = meta.genres,
        trailerUrl     = meta.trailerUrl
      )
    }

  private def fetchAllEntries(): Seq[ScreeningEntry] = {
    var entries = Seq.empty[ScreeningEntry]
    var page    = 1
    var hasNext = true
    while (hasNext) {
      val (pageEntries, next) = fetchPage(page)
      entries = entries ++ pageEntries
      hasNext = next
      page   += 1
    }
    entries
  }

  private def fetchPage(page: Int): (Seq[ScreeningEntry], Boolean) =
    parseJson(HttpRead.page(http, s"$ApiBase&page=$page"))

  private case class ScreeningEntry(
    movieTitle:     String,
    rawTitle:       String,
    dateTime:       LocalDateTime,
    posterUrl:      Option[String],
    filmUrl:        Option[String],
    bookingUrl:     Option[String],
    room:           Option[String] = None,
    runtimeMinutes: Option[Int]    = None,
    leadExcerpt:    Option[String] = None
  )

  private def parseJson(json: String): (Seq[ScreeningEntry], Boolean) = {
    val root    = Json.parse(json)
    val hasNext = (root \ "next").asOpt[Boolean].getOrElse(false)
    val days    = (root \ "results").asOpt[JsArray].map(_.value).getOrElse(Seq.empty)

    val entries = days.flatMap { day =>
      (day \ "subsections").asOpt[JsArray].map(_.value).getOrElse(Seq.empty).flatMap { sub =>
        (sub \ "entries").asOpt[JsArray].map(_.value).getOrElse(Seq.empty).flatMap(parseEntry)
      }
    }

    (entries.toSeq, hasNext)
  }

  private def parseEntry(entry: JsValue): Option[ScreeningEntry] = {
    val filmUrl    = (entry \ "url").asOpt[String].filter(_.contains("/filmy/"))
    val ticketType = (entry \ "ticket_type").asOpt[Int].getOrElse(0)

    if (filmUrl.isEmpty || ticketType != 2) None
    else {
      val rawTitle  = (entry \ "title").asOpt[String].getOrElse("").trim
      val baseTitle = KinoPalacoweClient.billedTitle(rawTitle)
      val title     = KinoPalacoweClient.cleanTitle(baseTitle, titles)
      val startDate = (entry \ "start_date").asOpt[String]
      val startTime = (entry \ "start_time").asOpt[String]

      for {
        dateStr <- startDate
        timeStr <- startTime
        if title.nonEmpty
      } yield {
        val dateTime  = LocalDateTime.parse(s"${dateStr}T${timeStr}")
        val photoPath = (entry \ "photo" \ "sizes" \ "lg").asOpt[String]
                          .filter(_.nonEmpty)
                          .orElse((entry \ "photo" \ "image").asOpt[String].filter(_.nonEmpty))
        val room = (entry \ "category").asOpt[String].filter(_.nonEmpty)
        val lead = (entry \ "lead").asOpt[String].map(tools.TextNormalization.stripHtml).filter(_.nonEmpty)
        val runtime = (entry \ "duration").asOpt[Int]
                        .orElse((entry \ "runtime").asOpt[Int])
                        .orElse((entry \ "length").asOpt[Int])
                        .orElse(lead.flatMap(runtimeFromProse))
        ScreeningEntry(
          movieTitle     = title,
          rawTitle       = rawTitle,
          dateTime       = dateTime,
          posterUrl      = photoPath.map(path => if (path.startsWith("http")) path else s"$BaseUrl$path"),
          filmUrl        = filmUrl,
          bookingUrl     = (entry \ "ticket_url").asOpt[String].filter(_.nonEmpty),
          room           = room,
          runtimeMinutes = runtime,
          // the site's teaser, always cut short: matching-only, the film page's synopsis is the whole text
          leadExcerpt    = lead.map(SynopsisProse.withoutCut).filter(_.nonEmpty)
        )
      }
    }
  }
}

object KinoPalacoweClient {

  private val LectureSeriesBanner = "Akademia Polskiego Filmu: "

  /** The card's title of a billed one. What follows the pipe decorates the film before it — a cycle ("Słodkie życie |
   *  Federico Fellini: ciao a tutti!"), an event ("Przez ścianę | Przedpremiera"), a festival — and is dropped; under the
   *  Akademia Polskiego Filmu lecture banner it is the FILM, the head only the lecture's topic ("Akademia Polskiego
   *  Filmu: Gatunki międzywojnia: Melodramat | Znachor"), so the card keeps all of it. The raw title always keeps all of
   *  it, for the resolver to read. */
  def billedTitle(rawTitle: String): String =
    if (rawTitle.startsWith(LectureSeriesBanner)) rawTitle
    else rawTitle.split(" \\| ").headOption.getOrElse("").trim

  /** Strip cycle decoration so a decorated screening collapses onto the same
   *  canonical row — and enriches off the same clean title — as the regular
   *  run: "Poranek dla dzieci: X" (kids' matinee), "DKF Zamek: X" (film-club),
   *  "WAJDA: re-wizje. X" (the Andrzej Wajda retrospective, which Kino Apollo
   *  lists under its own `Cykl „Wajda: re-wizje"` prefix — strip the Pałacowe
   *  shape here so both cinemas' screenings land on one row, not two). Public
   *  so the strip is unit-testable directly. */
  def cleanTitle(title: String, titles: TitleNormalizer): String =
    titles.cinemaClean(TitleRuleKey("kino-palacowe"), title)
}
