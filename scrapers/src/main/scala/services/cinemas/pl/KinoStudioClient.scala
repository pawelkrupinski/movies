package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, LocalTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Try}

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead}

/**
 * Kino Studio (Opole, run by MDK Opole). Its repertoire at
 * `mdk.opole.pl/kino-studio` is a hand-edited CMS page inside the
 * `div.ckeditor.clearfix` content block. One block per film, in document order:
 *   - an `<img>` (bare, or alone inside a `<p>`) → the poster heading the block
 *   - `<h3>DD.MM (...)` → the screening date (day.month, no year — inferred
 *     from `today`; a month before today rolls to next year)
 *   - `<p>godziny seansów: <strong>HH:MM [i HH:MM ...]</strong>` → times,
 *     separated by " i "; the hour separator is `:` since the 2026-08 rebuild
 *     and was `.` before it
 *   - `<h2>` (`<h1>` before the rebuild) → the film title
 *   - `<p>gatunek / reżyseria / obsada / produkcja / czas trwania: <strong>…`
 *     → genre, director, cast, countries + release year, runtime
 *   - `<p><em>` → synopsis (first `<em>` paragraph)
 *
 * Box-office only — no booking URLs. The page carries the cinema's whole
 * season, one weekly slot per film, so blocks repeat; before the rebuild it
 * usually held a single film.
 */
class KinoStudioClient(
  http:             HttpFetch,
  override val cinema: Cinema = KinoStudio,
  today:            => LocalDate
) extends SingleSiteScraper {

  protected def siteUrl: String = KinoStudioClient.RepertoireUrl

  // The first page that actually rendered the CMS content div, read lazily so a healthy in-season page costs one
  // request ([[KinoStudioClient.firstContent]]).
  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    KinoStudioClient.parse(KinoStudioClient.firstContent(KinoStudioClient.PageUrls.iterator.map(url => Try(HttpRead.page(http, url)))).fold(throw _, identity),
      cinema, today)
}

object KinoStudioClient {

  /** Of the slugs' page reads `attempts`, each read only once the one before it was passed over, the first that
   *  rendered the CMS content div. MDK moves the cinema between two slugs (`kino-studio` in season,
   *  `kino-studio-przerwa` over a break) and leaves whichever one is currently dead 404ing -- and the site's "Strona
   *  nie znaleziona" body carries `ckeditor` elements of its own, so only the content div tells a real page from it.
   *  NEITHER slug rendering content is a dead source, not a venue with no films: a failure (the last read's error,
   *  else the missing content's), so it surfaces RED on /uptime rather than white, where it would be
   *  indistinguishable from a genuinely film-dormant venue. Same guard as MsiClient / KinoAwangarda2Client /
   *  KinoPatriaClient. */
  def firstContent(attempts: Iterator[Try[String]]): Try[String] = {
    val (passedOver, rest) = attempts.span(!_.toOption.exists(hasContent))
    val failures = passedOver.toVector.flatMap(_.failed.toOption)
    rest.nextOption().getOrElse(Failure(failures.lastOption.getOrElse(new IllegalStateException(
      s"No repertoire content at any of ${PageUrls.mkString(", ")} " +
        s"— every page rendered without a `$ContentSelector` block (404 body?)"))))
  }

  val BaseUrl       = "https://mdk.opole.pl"
  val RepertoireUrl = s"$BaseUrl/kino-studio"
  /** MDK parks the cinema on this slug while it is on a seasonal break, and
   *  leaves the in-season slug dead until the season restarts. */
  val BreakUrl      = s"$BaseUrl/kino-studio-przerwa"
  /** In-season slug first, so a live repertoire always wins over the break page. */
  val PageUrls      = Seq(RepertoireUrl, BreakUrl)

  /** The CMS content block. Its ABSENCE is how a dead slug is told apart from a
   *  real page. `clearfix` is load-bearing: since the 2026-08 rebuild the site's
   *  404 body ships `ckeditor` elements too (a `title-section`, a modal pane),
   *  and only an editable content block carries both classes. */
  val ContentSelector = "div.ckeditor.clearfix"

  private def hasContent(html: String): Boolean =
    Option(Jsoup.parse(html, BaseUrl).selectFirst(ContentSelector)).isDefined

  /** "DD.MM" at the start of an `<h3>` heading. */
  private val DatePat = """^(\d{1,2})\.(\d{1,2})\b""".r

  /** "HH:MM" time tokens. The rebuilt page uses `:`; the older one used `.`. */
  private val TimePat = ScrapeClock.ClockPartsDotted.r

  /** Trailing release year on the `produkcja:` line ("Izrael, Włochy 2024"). */
  private val YearPat = """(\d{4})\s*$""".r

  /** Runtime on the `czas trwania:` line ("108 min"). */
  private val RuntimePat = """(\d{1,3})\s*min""".r

  /** The `produkcja / gatunek / reżyseria / obsada / czas trwania` fields of
   *  one film block. Each is read once: the first line that carries it wins. */
  private final case class FilmMeta(
    genres:    Seq[String] = Seq.empty,
    director:  Seq[String] = Seq.empty,
    cast:      Seq[String] = Seq.empty,
    countries: Seq[String] = Seq.empty,
    year:      Option[Int] = None,
    runtime:   Option[Int] = None
  )

  /** One film's block as the scan has read it so far. */
  private final case class FilmBlock(
    dates:    Seq[LocalDate]  = Seq.empty,
    times:    Seq[LocalTime]  = Seq.empty,
    poster:   Option[String]  = None,
    title:    Option[String]  = None,
    meta:     FilmMeta        = FilmMeta(),
    synopsis: Option[String]  = None,
    trailer:  Option[String]  = None
  ) {
    def showtimes: Seq[LocalDateTime] =
      (for  d <- dates; t <- times  yield LocalDateTime.of(d, t)).distinct.sorted
  }

  /** The scan's state: the films committed so far and the block being read. */
  private final case class Scan(films: Vector[(String, FilmBlock)] = Vector.empty, block: FilmBlock = FilmBlock()) {
    /** Commit the block being read, if it has a title — the element at hand
     *  belongs to the next one. A titled block with no showtimes is dropped; an
     *  untitled one keeps accumulating. */
    def flushed: Scan = block.title match {
      case Some(title) =>
        Scan(if block.showtimes.nonEmpty then films :+ (title -> block) else films, FilmBlock())
      case None => this
    }
    def edit(f: FilmBlock => FilmBlock): Scan = copy(block = f(block))
  }

  def parse(html: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val doc = Jsoup.parse(html, BaseUrl)
    // Only ever scan the CMS content div. The old fallback to the whole `<body>`
    // meant a 404 body (or any redesign) got the site's nav and footer fed to the
    // date/title state machine, which can only manufacture junk films — never
    // recover the real ones. `fetch` guarantees the div is present.
    val films = Option(doc.selectFirst(ContentSelector)).toSeq.flatMap(extractFilms(_, today))
    films.map { case (title, block) =>
      val meta = block.meta
      CinemaMovie(
        movie     = Movie(FormatTags.stripFormatTags(title), genres = meta.genres,
                          releaseYear = meta.year, runtimeMinutes = meta.runtime, countries = meta.countries),
        cinema    = cinema,
        posterUrl = block.poster,
        filmUrl   = Some(RepertoireUrl),
        synopsis  = block.synopsis,
        trailerUrl = block.trailer,
        cast      = meta.cast,
        director  = meta.director,
        showtimes = block.showtimes.map(dt => Showtime(dt, None)).sortBy(_.dateTime)
      )
    }
  }

  /** The poster that heads a film's block: a bare `<img>` child (the rebuilt
   *  page) or a `<p>` holding nothing but an `<img>` (the older one). */
  private def posterOf(el: Element): Option[String] = {
    val img =
      if el.tagName == "img" then Some(el)
      else if el.tagName == "p" && el.text.trim.isEmpty then Option(el.selectFirst("img"))
      else None
    img.flatMap(ScrapeImages.largestImageUrl)
  }

  /**
   * Walk the children of the content div in document order. The structure is
   * free-form CMS HTML, so we use a state machine: each `<h3>` that starts with
   * "DD.MM" opens a new date context; `<h1>`/`<h2>` names the film; accumulated
   * (date, time) pairs are folded into showtimes when the NEXT film's block
   * starts or the element stream ends.
   *
   * A block starts at its poster, at its date header, or at the `<hr>` the CMS
   * puts between films — whichever comes first — so a season page of 14 blocks
   * keeps each film's dates to itself. Flushing on the title instead (as this
   * did while the page only ever held one film) pooled every date onto film #1
   * and left the rest with none, because the date header precedes the title.
   */
  private def extractFilms(container: Element, today: LocalDate): Seq[(String, FilmBlock)] =
    container.children().asScala.foldLeft(Scan())((scan, el) => step(scan, el, today)).flushed.films

  /** One content-div child read into the scan. */
  private def step(scan: Scan, el: Element, today: LocalDate): Scan =
    posterOf(el) match {
      case Some(src) => scan.flushed.edit(_.copy(poster = Some(src)))
      case None => el.tagName match {
        case "hr"        => scan.flushed
        case "h1" | "h2" => scan.edit(_.copy(title = Some(el.text.trim).filter(_.nonEmpty)))
        case "h3"        => dateHeading(scan, el, today)
        case "p"         => scan.edit(paragraph(_, el))
        case "h4"        => scan.edit(trailerLink(_, el))
        case _           => scan
      }
    }

  /** Date line — "25.06 (czwartek) - ..."; only counted when the date regex
   *  matches, so non-date `<h3>`s (e.g. "REPERTUAR") are ignored. Times reset on
   *  every `<h3>` — each date block carries its own "godziny seansów" in the
   *  following `<p>`. */
  private def dateHeading(scan: Scan, el: Element, today: LocalDate): Scan = {
    val dated = DatePat.findFirstMatchIn(el.text).fold(scan) { m =>
      val date = ScrapeDates.monthDay(m.group(1).nn.toInt, m.group(2).nn.toInt).flatMap(ScrapeDates.upcomingMonthDate(_, today)) // `.nn`: the groups read here are mandatory
      scan.flushed.edit(block => block.copy(dates = block.dates ++ date))
    }
    dated.edit(_.copy(times = Seq.empty))
  }

  /** The `<h4>` "ZOBACZ ZWIASTUN" link under a film's synopsis: its YouTube trailer. */
  private def trailerLink(block: FilmBlock, el: Element): FilmBlock =
    block.copy(trailer = block.trailer.orElse(
      Option(el.selectFirst("a[href]")).map(_.attr("abs:href")).flatMap(ScraperParse.canonicalTrailer)))

  /** A `<p>`: the "godziny seansów:" times line, the metadata block, or the
   *  first synopsis paragraph (em-wrapped prose) — whichever it is first. */
  private def paragraph(block: FilmBlock, el: Element): FilmBlock = {
    val text  = el.text
    val lower = text.toLowerCase(Locale.ROOT)
    if lower.contains("godziny") || lower.contains("seansów") || lower.contains("seansow") then {
      val strong = Option(el.selectFirst("strong")).map(_.text).getOrElse(text)
      block.copy(times = TimePat.findAllMatchIn(strong).flatMap(m => ScrapeClock.clockAt(m, 1)).toSeq)
    }
    else if MetaLabels.exists(lower.contains) then block.copy(meta = metadata(block.meta, el))
    else if block.synopsis.isEmpty then
      block.copy(synopsis = Option(el.selectFirst("em")).map(_.text.trim).filter(_.length > 20))
    else block
  }

  /** Metadata block — gatunek, reżyseria, obsada, produkcja, czas trwania, each
   *  on a `<br/>`-separated line of ONE paragraph. `wholeOwnText` has no `<br>`,
   *  so the paragraph's HTML is split on `<br>` and each line's value read from
   *  its `<strong>`. */
  private def metadata(meta: FilmMeta, el: Element): FilmMeta =
    el.html.split("(?i)<br\\s*/?>").foldLeft(meta)(metaLine)

  /** One `label:&nbsp;<strong>value</strong>` line; a comma-split of the bold
   *  text yields a list. A field already read is kept. */
  private def metaLine(meta: FilmMeta, line: String): FilmMeta = {
    val label = line.toLowerCase(Locale.ROOT)
    MetaFields.collectFirst {
      case MetaField(labels, unread, read) if labels.exists(label.contains) && unread(meta) => read(meta, line)
    }.getOrElse(meta)
  }

  /** A metadata line's field: the labels that name it, whether `meta` has yet to read it, and how it reads it. */
  private final case class MetaField(labels: Seq[String], unread: FilmMeta => Boolean, read: (FilmMeta, String) => FilmMeta)

  /** [[metaLine]]'s fields, in order: a line is read into the first field it names that is still unread. */
  private val MetaFields: Seq[MetaField] = Seq(
    MetaField(Seq("gatunek"), _.genres.isEmpty, (meta, line) => meta.copy(genres = boldList(line))),
    MetaField(Seq("reżyseria", "rezyseria"), _.director.isEmpty, (meta, line) => meta.copy(director = boldList(line))),
    MetaField(Seq("obsada"), _.cast.isEmpty, (meta, line) => meta.copy(cast = boldList(line))),
    // "produkcja: Izrael, Włochy 2024" — countries then the release year, the
    // strongest TMDB-identity hint this page carries.
    MetaField(Seq("produkcja"), meta => meta.countries.isEmpty && meta.year.isEmpty, (meta, line) => {
      val value = bold(line)
      meta.copy(
        year      = YearPat.findFirstMatchIn(value).flatMap(m => m.group(1).nn.toIntOption), // `.nn`: the group is mandatory
        countries = ScraperParse.commaItems(YearPat.replaceAllIn(value, "")))
    }),
    MetaField(Seq("czas trwania"), _.runtime.isEmpty,
      (meta, line) => meta.copy(runtime = RuntimePat.findFirstMatchIn(bold(line)).flatMap(m => m.group(1).nn.toIntOption))) // `.nn`: the group is mandatory
  )

  /** A line's `<strong>` text; `&nbsp;` decodes to a non-breaking space,
   *  normalised back to a plain space before the trim. */
  private def bold(line: String): String =
    Option(Jsoup.parseBodyFragment(line).body.selectFirst("strong"))
      .map(_.text).getOrElse("").trim

  private def boldList(line: String): Seq[String] =
    ScraperParse.commaItems(bold(line))

  /** Labels of the one metadata paragraph — any of them means the whole
   *  `<br>`-separated block is worth splitting apart. */
  private val MetaLabels =
    Seq("gatunek", "reżyseria", "rezyseria", "obsada", "produkcja", "czas trwania")
}
