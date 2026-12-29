package services.cinemas.pl

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.ScrapeClock
import services.cinemas.common.{ListingLedger, ListingPages, ScrapeHorizon, SingleSiteScraper, SlotsToMovies}
import tools.{HttpFetch, HttpRead}

/**
 * MCSW Elektrownia cinema (Radom) — the film screen of the Mazowieckie
 * Centrum Sztuki Współczesnej "Elektrownia".  The site uses an ASP.NET MSI
 * ticketing system that renders its schedule as a static HTML page per day at:
 *
 *   https://kino.mcswelektrownia.pl/MSI/mvc/pl?sort=Date&date=YYYY-MM-DD&datestart=0
 *
 * The day pages are walked forward for as long as the programme lasts and
 * merged (see `fetch`).  Each day page lists all currently-running films as
 * `div.js-event-details-filter.movies-movie__single` blocks.  Within each block:
 *
 *   - `.movies-movie__single__title` (an `h2` or, since 2026-06-16, an `h3`) —
 *     a composite string, read by [[McswElektrowniaCinemaClient.parseTitle]]:
 *     "CLEAN TITLE, Country, genres, rating   KS N 2026D2D4410" — and since
 *     autumn 2026 also "OBCY-kryminał/Francja/15lat N, KS 2025T2D10184", the
 *     genre / country / age glued to the title by a dash. The countries, genres
 *     and age become the film's; the catalogue code's year is its production
 *     year and its letter the version (D dubbing, T subtitles, O the Polish
 *     original), beside its "2D".
 *   - `li[event-filter]` / `a[href^="/MSI/Default.aspx?event_id="]` — each
 *     list item is ONE screening occurrence; the anchor text is its time
 *     ("HH:MM") and the href is the per-occurrence booking URL.
 *     The list is rendered twice (desktop + mobile), so deduplicate by
 *     (time, event_id) before emitting showtimes.
 *   - `img[src^="/MSI/ImageData.ashx"]` — poster thumbnail.
 *
 * Films that appear on multiple days are aggregated by their normalised title
 * (trimmed, lowercased, before the first comma) so that the same film shown
 * on Tuesday and Thursday appears as one `CinemaMovie` with multiple
 * showtimes.
 *
 * This is an MSI portal, so [[MsiClient]]'s month route serves it too — but not
 * as well: measured 2026-08-05, `?sort=Name&date=2026-08` listed only 05–11
 * while the day route had four films on both the 13th and the 16th.  The
 * per-day walk stays.
 */
class McswElektrowniaCinemaClient(
  http:              HttpFetch,
  override val cinema: Cinema = McswElektrowniaCinema,
  today:             => LocalDate
) extends SingleSiteScraper {

  import McswElektrowniaCinemaClient.*

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    // Follow the programme rather than assume a week of it: on 2026-08-05 the
    // day route had films on the 13th and the 16th, both past the today+6 window
    // this used to ask for, so a fortnight of the schedule was invisible.
    // See [[ScrapeHorizon.liveDays]] — same walk as the other per-day clients.
    val byDate = scala.collection.mutable.LinkedHashMap.empty[LocalDate, Try[Seq[RawSlot]]]
    val _ = ScrapeHorizon.liveDays(today) { date => // the dates walked: what they hold was gathered on the way
      byDate.getOrElseUpdate(date, Try(HttpRead.page(http, dayUrl(date))).map(parseDayPage(_, date))).toOption.exists(_.nonEmpty)
    }
    ListingPages.requireAnyReached(byDate.values)
    val slots: Seq[RawSlot] = byDate.values.toSeq.flatMap(_.toOption).flatten

    // Group by normalised title and merge showtimes across days.
    SlotsToMovies.fold(slots, _.normTitle, s => Showtime(s.dateTime, Some(BookingBase + s.eventPath), format = s.parts.format)) {
      (_, group, showtimes) =>
        val head = group.first
        CinemaMovie(
          movie     = Movie(head.displayTitle, runtimeMinutes = group.flatMap(_.runtime).headOption, releaseYear = head.parts.year, countries = head.parts.countries,
            genres = head.parts.genres),
          cinema    = cinema,
          posterUrl = head.posterUrl,
          showtimes = showtimes,
          ageRating = head.parts.ageRating
        )
    }
  }
}

object McswElektrowniaCinemaClient {

  val BaseUrl    = "https://kino.mcswelektrownia.pl"
  val BookingBase = BaseUrl

  private val Runtime = """(?i)^czas:\s*(\d{1,3})\s*min.*""".r
  private val DateFmt = DateTimeFormatter.ofPattern("yyyy-MM-dd")

  def dayUrl(date: LocalDate): String =
    s"$BaseUrl/MSI/mvc/pl?sort=Date&date=${date.format(DateFmt)}&datestart=0"

  /** A raw (date + time) screening extracted from one day page. */
  private[cinemas] case class RawSlot(
    displayTitle: String,  // cleaned title for user display
    parts:        TitleParts,
    normTitle:    String,  // lowercased key for cross-day grouping
    posterUrl:    Option[String],
    dateTime:     LocalDateTime,
    eventPath:    String,  // e.g. "/MSI/Default.aspx?event_id=14125&typetran=0&..."
    runtime:      Option[Int] = None
  )

  /** What one composite title says: the film's title, and what its tail and catalogue code state. */
  private[cinemas] final case class TitleParts(title: String, year: Option[Int] = None, countries: Seq[String] = Nil,
                                               genres: Seq[String] = Nil, ageRating: Option[String] = None, format: List[String] = Nil)

  // "2026D2D4410" / "2025T2D10184" / "19532DT0004": production year, version letter, dimension, number.
  private val CatalogueCode = """\s*\b(\d{4})(?:([A-Z])([23]D)|([23]D)([A-Z]))\d+\s*$""".r
  // The venue's markers before the code ("KS N"), and a note in brackets ("(kopia cyfrowa 4K, …)").
  private val Markers       = """(?:\s*,?\s*\b(?:KS|N)\b)+\s*$""".r
  private val Note          = """\s*\([^)]*\)""".r
  /** A title and, after a dash, the tail glued to it ("OBCY-kryminał/Francja"). */
  private val DashedTitle  = """(.+?\S)\s*[-–]\s*(\S.*)""".r
  private val Age           = """(?i)^(?:od\s*)?(\d{1,2})\s*lat(?:\s+(?:KS|N))*$""".r
  private val VersionOf     = Map('D' -> "DUB", 'T' -> "NAP")
  private val VersionWords  = Map("dubbing" -> "DUB", "napisy" -> "NAP", "lektor" -> "LEK")
  /** The genres this venue writes (lower-cased), "fatasy" its own spelling. */
  private val Genres = Set("animowany", "animacja", "dramat", "obyczajowy", "komedia", "romans", "thriller", "horror",
    "kryminał", "familijny", "fantasy", "fatasy", "sci-fi", "przygodowy", "dokumentalny", "biograficzny", "historyczny",
    "kostiumowy", "muzyczny", "musical", "wojenny", "western", "akcja", "sensacyjny", "psychologiczny", "polityczny",
    "katastroficzny", "baśń", "romantyczna", "romantyczny", "kryminalny", "mystery")

  private enum Piece { case Country(name: String); case Genre(name: String); case AgeOf(years: String); case Version(token: String) }

  /** One tail segment as what it states, or `None` when it states nothing this venue writes. */
  private def piece(raw: String): Option[Seq[Piece]] = {
    val t = raw.trim
    val country = models.CountryNames.canonical(t)
    if t.isEmpty then Some(Nil)
    else if services.identity.measures.IdentityMeasures.countryCode(country).isDefined then Some(Seq(Piece.Country(country)))
    else Age.findFirstMatchIn(t).map(m => Seq(Piece.AgeOf(m.group(1).nn))) // `.nn`: the group is mandatory
      .orElse(VersionWords.get(t.toLowerCase(Locale.ROOT)).map(v => Seq(Piece.Version(v))))
      .orElse(Option.when(t.toLowerCase(Locale.ROOT).split("\\s+").forall(Genres))(t.toLowerCase(Locale.ROOT).split("\\s+").toSeq.map(Piece.Genre(_))))
  }

  private def isCapitalised(segment: String): Boolean =
    segment.exists(_.isLetter) && segment == segment.toUpperCase(Locale.ROOT)

  /** Read a composite title (see the class doc). A dash tail is the title's only when one of its
   *  segments states nothing this venue writes ("SZTUKA NA EKRANIE-HAUSER" keeps its performer). */
  private[cinemas] def parseTitle(raw: String): TitleParts = {
    val code    = CatalogueCode.findFirstMatchIn(raw.trim)
    val body    = Note.replaceAllIn(code.fold(raw.trim)(m => raw.trim.take(m.start)), "")
    val unmarked = Markers.replaceFirstIn(body, "").trim
    val segments = unmarked.split(",").map(_.trim).toSeq
    // The title is written in capitals and the facts after it are not (genres,
    // age) or are names `piece` knows (countries), so a capitalised segment that
    // states nothing is still the title's — "POWIEDZ MI, CO CZUJESZ".
    val titleSegments = 1 + segments.drop(1).takeWhile(s => isCapitalised(s) && s.split("/").exists(piece(_).isEmpty)).size
    val (head, rest) = (segments.take(titleSegments).mkString(", "), segments.drop(titleSegments))
    val dashed = head match {
      case DashedTitle(name, rest) =>
        val tail = rest.nn.split("/").toSeq.map(piece) // `.nn`: the bound group is mandatory
        Option.when(tail.forall(_.isDefined))(name.nn.trim -> tail.flatten.flatten) // `.nn`: the bound group is mandatory
      case _ => None
    }
    val (title, fromDash) = dashed.getOrElse(head.trim -> Nil)
    val pieces = fromDash ++ rest.flatMap(_.split("/")).flatMap(piece(_).getOrElse(Nil))
    val version = code.flatMap(m => Option(m.group(2)).orElse(Option(m.group(5)))).flatMap(l => l.headOption.flatMap(VersionOf.get))
    val dim     = code.flatMap(m => Option(m.group(3)).orElse(Option(m.group(4))))
    TitleParts(
      title     = title,
      year      = code.map(_.group(1).nn.toInt).filter(y => y >= 1888 && y <= 2100), // `.nn`: the group is mandatory
      countries = pieces.collect { case Piece.Country(c) => c }.distinct,
      genres    = pieces.collect { case Piece.Genre(g) => g }.distinct,
      ageRating = pieces.collectFirst { case Piece.AgeOf(a) => a },
      format    = (dim.toList ++ version.toList ++ pieces.collect { case Piece.Version(v) => v }).distinct)
  }

  private[cinemas] def parseDayPage(html: String, date: LocalDate): Seq[RawSlot] = {
    val document = Jsoup.parse(html)
    document.select("div.js-event-details-filter.movies-movie__single").asScala.toSeq.flatMap { block =>
      // The title sits on `.movies-movie__single__title`; the site has rendered
      // this as both `h2` (2026-06 capture) and `h3` (2026-06-16 onward), so
      // match on the class alone rather than pinning the heading level.
      val rawTitle = Option(block.selectFirst(".movies-movie__single__title"))
        .map(_.text.trim).getOrElse("")
      if rawTitle.isEmpty then Seq.empty
      else {
        val parts        = parseTitle(rawTitle)
        val displayTitle = parts.title
        val normTitle    = displayTitle.trim.toLowerCase(Locale.ROOT)

        val posterUrl = Option(block.selectFirst("img[src]"))
          .map(_.attr("src").trim)
          .filter(_.startsWith("/MSI/ImageData.ashx"))
          .map(BaseUrl + _)

        // Each `li[event-filter]` is one screening slot; the anchor carries the
        // time as its visible text and the booking path as href.  The list is
        // rendered twice (desktop + mobile), so deduplicate by (eventPath, timeStr).
        // "czas: 99 min." in the block's more-info list
        val runtime = block.select("ul.movies-movie__single__moreinfo li").asScala.map(_.text).collectFirst { case Runtime(m) => m.nn.toInt } // `.nn`: the bound group is mandatory

        val seenKeys = collection.mutable.Set.empty[(String, String)]
        block.select("li[event-filter] a[href^=\"/MSI/Default.aspx?event_id=\"]").asScala.toSeq.flatMap { anchor =>
          val timeStr  = anchor.text.trim
          val timeOpt  = ScrapeClock.parseHHmm(timeStr)
          val path     = anchor.attr("href").trim
          val key      = (path, timeStr)
          timeOpt.filter(_ => seenKeys.add(key)).toSeq.map(time => RawSlot(displayTitle, parts, normTitle, posterUrl, LocalDateTime.of(date, time), path, runtime))
        }
      }
    }
  }
}
