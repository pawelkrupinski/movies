package services.cinemas.pl

import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ListingLedger, ScrapeClock, ScraperParse, ScrapeRuntime}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail, ListingPages, VenueCredits}
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

class RialtoClient(http: HttpFetch
) extends CinemaScraper with DetailEnricher {


  val cinema: Cinema = Rialto
  private val RepertoireUrl = "https://www.kinorialto.poznan.pl/repertuar/"
  private val BaseUrl       = "https://www.kinorialto.poznan.pl"


  private val DateTimePat = rx"""- (\d{4}-\d{2}-\d{2}) (${ScrapeClock.IsoClockText}) -"""
  // The event page (not the repertoire listing) heads the description with a
  // pipe-delimited parameters line whose first segment is the genre list:
  //   `<p class="movie-parameters">Dramat, Komedia | 120 min</p>`
  //   `<p class="movie-parameters">Przygodowy Horror Sci-Fi | Od lat 12 | 99 min</p>`
  //   `<p class="movie-parameters">Fantastyczny / romantyczny | 90 min</p>`
  //   `<p class="movie-parameters">Animowany | 55 min</p>`
  // Genres are delimited inconsistently across pages — by comma, by a bare
  // space, or by " / " — so split the first segment on any run of those. The
  // remaining segments are an optional age rating and the runtime. Capture the
  // first segment; the `|` is required so a duration-only line ("55 min") can't
  // masquerade as a genre.
  private val GenrePat    = """movie-parameters[^>]*>\s*([^<|]+?)\s*\|""".r
  // Genre separators: a comma, slash or whitespace character (a run of them leaves empty pieces, which are dropped).
  // Hyphens stay intact so "Sci-Fi" survives as one genre.
  private val GenreSepPat = """[,/\s]""".r
  // A first segment that is itself an age rating ("Od lat 12", "b.o.") or a
  // runtime means the film simply has no genre — don't emit it as one. Nor does
  // the page's own placeholder "Gatunek nieznany" ("genre unknown"), which the
  // separator split read as the two genres "Gatunek" and "Nieznany" — and which,
  // on a re-read, overruled the real genres the page had given the day before.
  private val NonGenreSegmentPat = """(?i)(?:od lat \d+|b\.o\.|\d+\s*min|gatunek\s+nieznany)""".r // matched whole: see parseGenres

  private val NonFilmTitlePatterns = Seq("bilet podarunkowy", "karta podarunkowa", "voucher")

  private def isNonFilmEntry(title: String): Boolean =
    NonFilmTitlePatterns.exists(title.toLowerCase(Locale.ROOT).contains)

  private case class FilmEntry(
    title:          String,
    eventUrl:       String,
    posterUrl:      Option[String],
    synopsis:       Option[String],
    director:       Seq[String],
    cast:           Seq[String],
    runtimeMinutes: Option[Int]     = None,
    releaseYear:    Option[Int]     = None,
    countries:      Seq[String]     = Seq.empty
  )

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(RepertoireUrl, BaseUrl)
  override def sourceUrl: Option[String] = Some(BaseUrl)

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val filmEntries = parseRepertoire(HttpRead.page(http, RepertoireUrl))

    val eventDataByUrl: Map[String, Option[EventData]] =
      ListingPages.readMore("rialto-events", filmEntries.map(_.eventUrl).distinct, identity[String], maxConcurrent = 1, timeout = ListingPages.SlowPageTimeout) { url =>
        Option(HttpRead.page(http, url)).map(html => EventData(parseEventPage(html), parseGenres(html)))
      }.toMap

    def eventData(entry: FilmEntry) = eventDataByUrl.get(entry.eventUrl).flatten
    SlotsToMovies.foldBlocks(filmEntries, _.title.toUpperCase(Locale.ROOT), eventData(_).toSeq.flatMap(_.showtimes),
      distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.asGrouped) { (_, group, allShowtimes) =>
        val primary = group.first
        val genres  = group.flatMap(eventData).flatMap(_.genres).distinct
        Some(CinemaMovie(
          movie     = Movie(primary.title, primary.runtimeMinutes, primary.releaseYear, countries = primary.countries, genres = genres),
          cinema    = Rialto,
          posterUrl = primary.posterUrl,
          filmUrl   = Some(primary.eventUrl),
          synopsis  = primary.synopsis,
          director  = primary.director,
          cast      = primary.cast,
          showtimes = allShowtimes
        ))
    }
  }

  override val detailGroup: String = "rialto"

  /** Deferred per-event detail fetch — the EnrichDetails task calls this with
   *  the movie's filmUrl (the event page URL). Parses genres, synopsis,
   *  director, runtime, year, and countries from the event page. None on
   *  fetch failure so the task stays stale and is retried rather than
   *  recording an empty result as fresh.
   *
   *  A durable 404/410 escapes rather than folding into None, so a page that is
   *  gone for good gets stamped instead of retried every tick — see [[DetailFetchOutcome]]. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(http, ref).map { html =>
      val span     = Option(Jsoup.parse(html).selectFirst("span.text"))
      val lines    = span.map(RialtoClient.textLines).getOrElse(Array.empty[String])
      val fullText = span.map(_.text())
      FilmDetail(
        synopsis       = RialtoClient.synopsisOf(lines),
        cast           = RialtoClient.castOf(lines),
        director       = RialtoClient.directorsOf(lines),
        runtimeMinutes = fullText.flatMap(RialtoClient.runtimeIn),
        releaseYear    = fullText.flatMap(RialtoClient.yearIn),
        countries      = RialtoClient.countriesOf(lines),
        genres         = parseGenres(html)
      )
    }

  private def parseRepertoire(html: String): Seq[FilmEntry] =
    html.split("""<hr class="table-seperator"/>""").toSeq.flatMap { blockHtml =>
      val block = Jsoup.parseBodyFragment(blockHtml)

      for
        link     <- Option(block.selectFirst("""a[title^="Film:"]"""))
        rawTitle <- Option(block.selectFirst("div.title")).map(_.text().trim)
        entry    = filmEntry(block, link.attr("href"), RialtoClient.normalizeTitle(rawTitle))
        if !isNonFilmEntry(entry.title)
      yield entry
    }

  /** The film a block lists: the event page at `href` (a path or a full URL), under its cleaned `title`. */
  private def filmEntry(block: org.jsoup.nodes.Document, href: String, title: String): FilmEntry = {
    val eventUrl = if href.startsWith("http") then href else BaseUrl + href

    // Restrict to the actual movie image container — otherwise the first block
    // (which still includes the page header) picks up the Facebook-login icon.
    val posterUrl = Option(block.selectFirst(".list-item-image img[src], .image img[src]")).map(_.attr("src"))

    val span     = Option(block.selectFirst("span.text"))
    val lines    = span.map(RialtoClient.textLines).getOrElse(Array.empty[String])
    val fullText = span.map(_.text())

    FilmEntry(title, eventUrl, posterUrl, RialtoClient.synopsisOf(lines), RialtoClient.directorsOf(lines),
      RialtoClient.castOf(lines), fullText.flatMap(RialtoClient.runtimeIn), fullText.flatMap(RialtoClient.yearIn), RialtoClient.countriesOf(lines))
  }

  private case class EventData(showtimes: Seq[Showtime], genres: Seq[String])

  /** Genres from the event page's `movie-parameters` line, when present.
   *  Split on the page's inconsistent comma / space / slash delimiters and
   *  title-cased to match the genres TMDB / Filmweb and the other cinemas
   *  contribute. Empty for pages without the marker or whose first segment is
   *  an age rating / runtime / the "genre unknown" placeholder rather than a genre. */
  def parseGenres(html: String): Seq[String] =
    GenrePat.findFirstMatchIn(html).map(_.group(1).nn.trim).filterNot(NonGenreSegmentPat.matches).map { segment => // `.nn`: the group is mandatory
      GenreSepPat.split(segment).map(_.trim).filter(_.nonEmpty)
        .map(tools.TextNormalization.titleCaseIfAllLower).toSeq
    }.getOrElse(Seq.empty)

  private def parseEventPage(html: String): Seq[Showtime] = {
    val document = Jsoup.parse(html)
    document.select("a.b24-button.show[href][title]").asScala.flatMap { a =>
      val href  = a.attr("href")
      val title = a.attr("title")
      val url   = if href.startsWith("http") then href else BaseUrl + href
      DateTimePat.findFirstMatchIn(title).flatMap { dt =>
        ScraperParse.isoDateTime(s"${dt.group(1)}T${dt.group(2)}")
          .map(dateTime => Showtime(dateTime, Some(url)))
      }
    }.toSeq.distinctBy(_.dateTime)
  }
}

object RialtoClient {

  // The metadata line on Rialto looks like "Ukraina 2026, 90 minut" or "Polska, Niemcy, 2026, 124 min" — everything
  // before the first 4-digit year is the production country (or comma-separated countries).
  private val CountriesPat = """(?s)^(.+?)\s*,?\s+(?:19|20)\d{2}\b""".r

  /** A film's `span.text` description as its `<br>`-separated lines, each as plain text. Most open on a head paragraph --
   *  the quoted title, the director line (`Reż. ...`), the countries-year-runtime line -- and after a blank line the
   *  synopsis. GAZELLE's (2026-12-05) opens on the synopsis instead, then a paragraph of labelled credits ("Reżyseria: …",
   *  "Obsada: …", "Czas trwania: 100 minut"), then "***" and the same again in English. */
  private def textLines(span: Element): Array[String] =
    span.html().split("(?i)<br\\s*/?>").map(l => Jsoup.parseBodyFragment(l).body().text().trim)

  /** The description's paragraphs, the runs of lines between blank ones, up to a "***" divider: what follows one
   *  repeats the description in another language. */
  private def paragraphs(lines: Array[String]): Seq[Seq[String]] =
    val (closed, last) = lines.toSeq.takeWhile(_ != "***").foldLeft((Vector.empty[Vector[String]], Vector.empty[String])) {
      case ((done, current), line) => if line.isEmpty then (done :+ current, Vector.empty) else (done, current :+ line)
    }
    (closed :+ last).filter(_.nonEmpty)

  /** A synopsis line runs on; no head or credit line is this long. */
  private val ProseLine    = 150
  private val LabelledLine = """^[\p{L} ]{3,30}:\s*\S""".r

  private def isProse(paragraph: Seq[String]): Boolean   = paragraph.exists(_.length >= ProseLine)
  private def isCredits(paragraph: Seq[String]): Boolean = paragraph.forall(LabelledLine.findFirstIn(_).isDefined)

  /** The prose paragraphs, past a head that is not prose and leaving out a paragraph of labelled credits. */
  private def synopsisOf(lines: Array[String]): Option[String] = {
    val body = paragraphs(lines) match {
      case head +: rest if !isProse(head) => rest
      case all                            => all
    }
    Option(body.filterNot(isCredits).flatten.mkString("\n").trim).filter(_.nonEmpty)
  }

  /** The lines of the paragraphs that are no prose: the head and the labelled credits. */
  private def creditLines(lines: Array[String]): Seq[String] = paragraphs(lines).filterNot(isProse).flatten

  private def directorsOf(lines: Array[String]): Seq[String] =
    lines.find(_.startsWith("Reż. ")).toSeq.flatMap(l => ScraperParse.commaItems(l.stripPrefix("Reż. "))) match {
      case Seq() => VenueCredits.parse(creditLines(lines)).director
      case names => names
    }

  private def castOf(lines: Array[String]): Seq[String] = VenueCredits.parse(creditLines(lines)).cast

  /** The countries before the year on the first line naming a year that is not the director line; the optional
   *  trailing comma of the "..Niemcy, 2026" form leaves an empty item, which the comma split drops. */
  private def countriesOf(lines: Array[String]): Seq[String] =
    lines.find(l => ScraperParse.YearToken.findFirstIn(l).isDefined && !l.toLowerCase(Locale.ROOT).startsWith("reż"))
      .flatMap(l => CountriesPat.findFirstMatchIn(l).map(_.group(1).nn.trim)) // `.nn`: the group is mandatory
      .toSeq.flatMap(ScraperParse.commaItems)

  private def runtimeIn(text: String): Option[Int] = ScrapeRuntime.runtimeMinutesIn(text)

  private def yearIn(text: String): Option[Int] = ScraperParse.yearTokenIn(text)

  /** Rialto-specific title cleanup: drop the cycle prefix and the event-
   *  decoration suffix. Casing is NOT done here — the shared, banner-aware
   *  `TitleNormalizer.recase` cases every cinema's title once at the scrape
   *  choke point (`MovieCache.recordCinemaScrape`). Public so it can be
   *  unit-tested directly. */
  def normalizeTitle(raw: String): String = stripPreviewSuffix(stripCyclePrefix(raw))

  // Recurring-programme prefixes whose screenings are their OWN row, not folded
  // into the base film — a senior-club showing targets a distinct audience and
  // is listed separately. Matched on the registered programme set so the row
  // still enriches off the clean base title (see TitleNormalizer.ProgrammePrefix).
  private def stripCyclePrefix(title: String): String = {
    val colonIndex = title.indexOf(": ")
    if colonIndex != -1 && colonIndex < 30 then {
      val prefix = title.substring(0, colonIndex)
      if prefix.equalsIgnoreCase("Filmowy Klub Seniora") then title
      else if prefix != prefix.toUpperCase(Locale.ROOT) then title.substring(colonIndex + 2) else title
    } else title
  }

  // Promo decoration the page tacks onto a film's title for preview screenings
  // ("Ojczyzna - pokaz przedpremierowy"). Strip it so the entry merges with the
  // same film's regular run here and at the other cinemas. Case-insensitive —
  // raw titles arrive upper-cased — and tolerant of either dash the page uses.
  private val PreviewSuffixPat = """(?i)\s*[-–]\s*pokaz przedpremierowy\s*$""".r

  private def stripPreviewSuffix(title: String): String =
    PreviewSuffixPat.replaceFirstIn(title, "")
}
