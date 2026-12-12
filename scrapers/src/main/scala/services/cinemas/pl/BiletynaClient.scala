package services.cinemas.pl

import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter


import models.*
import org.jsoup.Jsoup
import play.api.Logging
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{CinemaScraper, DetailEnricher, FilmDetail, ListingLedger, ListingPages, OnlyMovieEventsFilter, ScrapeRuntime, SlotsToMovies}
import services.titles.NonMovieEventClassifier
import tools.JsonLdNodes
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * Generic client for any cinema ticketed through the biletyna.pl platform. The
 * venue's place page (`biletyna.pl/<City>/<Venue>`) is server-rendered and
 * carries a single `<script type="application/ld+json">` block: a schema.org
 * `Place` whose `events` array lists the programme (up to the cap below), one
 * `ScreeningEvent` per screening. Everything the listing needs is in it; the
 * film's synopsis and trailer come from its page, read once per film for the platform ([[BiletynaFilmPage]]):
 *   - `name`      → film title (some venues publish a descriptive
 *                   `„Title" | reżyseria: Director | Country Year` form; see
 *                   [[BiletynaClient.parseTitle]])
 *   - `startDate` → ISO-8601 with offset ("2026-06-06T18:00:00+02:00")
 *   - `url`       → biletyna film page (`/film/<slug>?eid=N#opis`), reused as
 *                   both the film URL and the booking link
 *   - `image`     → poster (`biletyna.pl/file/get/id/N`)
 *
 * The place page stops at the venue's first 50 events (every busy venue shows
 * exactly 50: Kino Kameralne's run three weeks out of the 132 it sells). When
 * it is full, the rest comes from `/ajax/events?params[h]=<hall>` — the feed
 * the page's own "more events" scroller reads, keyed by the hall id the page
 * declares in its `get_filter` script variable — paged `ipp` at a time until
 * a page comes back short. Its records carry the same event id, title and
 * start time, and a `category_id` in place of the `@type`
 * ([[BiletynaClient.EventTypeByCategory]]). The two lists are merged on the
 * booking link, since the feed can omit an event the page still shows.
 *
 * One instance per venue, captured by its place page + `cinema`, so adding a
 * biletyna-hosted cinema is a new line in its town's venue registry
 * (`PolishVenue.Biletyna`, `services.cinemas.pl.venues`), not a new client (OCP). Several were previously scraped from
 * Filmweb, which had silently gone empty or stale for them.
 *
 * biletyna.pl 403s our datacenter IP (Cloudflare waiting-room), so the catalog
 * routes these through the `bnFetch` seam — the residential proxy in
 * production, the fixture fake in tests.
 *
 * @parameter http    HTTP client (the biletyna fetch seam in production).
 * @parameter page    The venue's biletyna place page, e.g.
 *                `https://biletyna.pl/Gdansk/Kino-Kameralne-Cafe`.
 * @parameter cinema  The [[Cinema]] source tag attached to every [[CinemaMovie]].
 * @parameter detailHttp  The film pages' fetch (`http` when none): in production the catalogue's shared detail cache over the same
 *                egress, so a film's page is read once per TTL for every biletyna venue ([[BiletynaFilmPages]]).
 */
class BiletynaClient(http: HttpFetch, page: BiletynaPlacePage, override val cinema: Cinema,
                     // The hall this page lists, where a venue has a page per hall
                     // (see `MultiListingScraper`); stamped on every showtime.
                     room: Option[String] = None,
                     // The shared national event feed ([[BiletynaNationalFeed]]); a
                     // venue it lists is read from it, one it doesn't — or every
                     // venue while it fails — off the place page as before.
                     nationalFeed: Option[BiletynaNationalFeed] = None,
                     detailHttp: Option[HttpFetch] = None)
    extends CinemaScraper with OnlyMovieEventsFilter with DetailEnricher with Logging {

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(page.url)
  override def sourceUrl: Option[String] = Some(page.url)

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] =
    fromNationalFeed.getOrElse(fromPlacePage())
      .map(m => m.copy(showtimes = m.showtimes.map(_.copy(room = room))))

  // ── deferred detail: the film page's synopsis, poster and trailer, which neither the place page nor the feed carries ──

  /** One group for the platform: a film page is the same page at every venue ([[BiletynaFilmPage]]). */
  override val detailGroup: String = BiletynaFilmPages.DetailGroup
  override def pagesSharedAcrossVenues: Boolean = true
  /** One /uptime row for the platform's film pages, not one per venue. */
  override def enrichmentServiceOverride: Option[String] = Some("Biletyna Enrichment")
  private val filmPages = new BiletynaFilmPages(detailHttp.getOrElse(http))
  /** `ref` is the listing's `filmUrl`: the film page itself, without the event's `eid`. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = filmPages.fetchFilmDetail(ref)

  private def fromNationalFeed: Option[Seq[CinemaMovie]] =
    nationalFeed.flatMap { feed =>
      try feed.eventsAt(page).map(records => BiletynaClient.parse("", cinema, records))
      catch { case e: Exception =>
        logger.warn(s"biletyna national feed unreadable, reading ${page.url} instead: ${e.getMessage}")
        None
      }
    }

  private def fromPlacePage(): Seq[CinemaMovie] = {
    val html = HttpRead.page(http, page.url)
    BiletynaClient.parse(html, cinema, BiletynaClient.remainingEvents(http, page, html))
  }
}

object BiletynaClient {

  // schema.org `startDate` is ISO-8601 with a zone offset; we keep only the
  // wall-clock LocalDateTime (the rest of the app reasons in Warsaw local time).
  private val IsoOffset = DateTimeFormatter.ISO_OFFSET_DATE_TIME

  private case class RawSlot(eventTypes: Seq[String], title: String, dateTime: java.time.LocalDateTime, url: String, poster: Option[String],
                             runtimeMinutes: Option[Int] = None,
                             format: List[String] = Nil)

  /** The ticketing default a venue leaves unedited: 53% of films' `duration`s are exactly this
   *  ("Hot Spot", 130 minutes, among them), so it says nothing about the film. */
  private val DefaultDurationMinutes = 90

  /** A screening's JSON-LD `duration` ("PT1H41M") as the film's running time, unless it is the
   *  default: the non-default ones matched TMDB within 5 minutes for 39 of 49 films checked. */
  private def runtimeOf(duration: String): Option[Int] =
    ScrapeRuntime.isoDurationMinutes(duration).filter(_ != DefaultDurationMinutes)

  /** schema.org `@type`s biletyna stamps on the venue's own LIVE stage/music
   *  programming, which shares the ticketing surface with its film screenings
   *  (a theatre play, a kabaret/stand-up night, a concert/recital, a film
   *  quiz). Films are `ScreeningEvent`; these are never films, so we drop them
   *  on the structured type — the high-precision signal the venue exposes —
   *  rather than the title (many, e.g. „Być Kobietą" — Czyli Szaleństwa
   *  Dojrzałej Młodości, a TheaterEvent, carry no event vocabulary for the
   *  title-based [[NonMovieEventClassifier]] to catch).
   *
   *  `ChildrensEvent` is deliberately NOT here: a real kids' film is tagged it
   *  too (e.g. „Willow i tajemniczy las"), so dropping the type would drop a
   *  film — the one regression worse than a stray event. Those are left to the
   *  title classifier ([[OnlyMovieEventsFilter]]), which catches the theatrical
   *  ones via their „…Teatralne popołudnie…" naming. Likewise any unrecognised
   *  type is kept: missing a non-film row is cosmetic, dropping a film is not.
   *  An event typed by an array (JSON-LD allows one) is live only when every
   *  type is: `["MusicEvent","Event"]` is a concert, `["ScreeningEvent","Event"]`
   *  a film. */
  private val NonFilmEventTypes = Set("TheaterEvent", "ComedyEvent", "MusicEvent", "DanceEvent", "Event")

  /** A non-film `@type` is NOT enough to drop an event: "event cinema"
   *  broadcasts (André Rieu, NT Live, a `retransmisja`) are screened content the
   *  app keeps, yet biletyna tags them `MusicEvent`/`TheaterEvent` just like a
   *  live concert. Honour the same broadcast veto the title classifier uses so
   *  these survive the structured-type filter. */
  private def isLiveEventType(slot: RawSlot): Boolean =
    slot.eventTypes.nonEmpty && slot.eventTypes.forall(NonFilmEventTypes) && !NonMovieEventClassifier.isScreenedBroadcast(slot.title)

  /** The events the place page lists (its JSON-LD), plus `more` — the feed
   *  records past the page's cap ([[remainingEvents]]) — merged on the booking
   *  link, so an event both carry counts once. */
  def parse(html: String, cinema: Cinema, more: Seq[JsValue] = Seq.empty): Seq[CinemaMovie] = {
    val listed = jsonLdNodes(html).flatMap(parseEvents) ++ more.flatMap(parseFeedEvent)
    // Only the feed states a screening's format; the place page's copy of the same event takes it from there.
    val formatByUrl = listed.filter(_.format.nonEmpty).map(s => s.url -> s.format).toMap
    val slots = listed
      .distinctBy(_.url)
      .map(s => s.copy(format = formatByUrl.getOrElse(s.url, Nil)))
      .filterNot(isLiveEventType)

    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, Some(s.url), format = s.format)) { (rawName, group, showtimes) =>
      val parsed = parseTitle(rawName)
      CinemaMovie(
        movie     = Movie(
          title          = parsed.title,
          // The length most of its screenings state, when any states one.
          runtimeMinutes = group.flatMap(_.runtimeMinutes).groupBy(identity).maxByOption { case (m, n) => (n.size, m) }.map(_._1),
          releaseYear    = parsed.year,
          countries   = parsed.countries,
          rawTitle    = parsed.rawTitle
        ),
        cinema    = cinema,
        posterUrl = group.flatMap(_.poster).headOption,
        // The film's one page, not the event's booking link: the page is read once for every venue showing the film.
        filmUrl   = group.map(s => BiletynaFilmPage.pageOf(s.url)).headOption,
        director  = parsed.directors,
        showtimes = showtimes
      )
    }
  }

  /** The film title plus any metadata split out of biletyna's descriptive
   *  title form (see [[parseTitle]]). For a plain title `rawTitle` is `None`,
   *  the lists empty — the client did no cleanup. */
  private case class ParsedTitle(
    title:     String,
    rawTitle:  Option[String],
    directors: Seq[String],
    countries: Seq[String],
    year:      Option[Int]
  )

  // A `reżyseria: …` segment carrying one or more comma-separated directors.
  private val DirectorSegment = """(?i)reżyseria\s*:\s*(.+)""".r
  // A trailing `Country[, Country…] Year` segment, e.g. "Czechy 2025" or
  // "Polska, Francja 2024".
  private val CountryYearSegment = """(.+?)\s+(\d{4})""".r

  /** Most biletyna venues publish the bare film title as the JSON-LD `name`,
   *  but some (e.g. Kinoteatr Rondo) publish the descriptive form
   *  `„Title" | reżyseria: Director[, …] | Country[, …] Year`. When the
   *  `reżyseria:` marker is present we treat the `|`-separated string as that
   *  form: the first segment (unquoted) is the title, and director / countries
   *  / year are lifted into their own fields. Without the marker the string is
   *  returned verbatim — a pipe in a plain title (a concert "Artist | Venue")
   *  must not be mistaken for a metadata separator. */
  private def parseTitle(raw: String): ParsedTitle = {
    val segments = raw.split('|').map(_.trim).filter(_.nonEmpty).toSeq
    segments match {
      case title +: metadata if metadata.nonEmpty && segments.exists(DirectorSegment.matches) =>
        val directors = segments.collectFirst { case DirectorSegment(ds) => splitList(ds) }.getOrElse(Seq.empty)
        val (countries, year) = metadata.collectFirst {
          case CountryYearSegment(cs, y) => (splitList(cs), y.toIntOption)
        }.getOrElse((Seq.empty, None))
        ParsedTitle(stripQuotes(title), Some(raw), directors, countries, year)
      case _ => ParsedTitle(raw.trim, None, Seq.empty, Seq.empty, None)
    }
  }

  private def splitList(s: String): Seq[String] =
    s.split(',').map(_.trim).filter(_.nonEmpty).toSeq

  // Strip the wrapping quotation marks biletyna puts around the title: Polish
  // „ … " (U+201E … U+201D), curly " … " (U+201C … U+201D) or plain ".
  private def stripQuotes(s: String): String =
    s.replaceAll("""^["„“]+|["”]+$""", "").trim

  /** Every schema.org node of the page's JSON-LD ([[JsonLdNodes]]). biletyna
   *  renders exactly one (the `Place`), but we scan all to stay robust to
   *  layout changes. */
  private def jsonLdNodes(html: String): Seq[JsValue] = JsonLdNodes.of(Jsoup.parse(html)).all

  /** Pull every event out of one JSON-LD node, keeping its schema.org `@type`s
   *  so [[parse]] can drop the venue's live stage/music programming (see
   *  [[NonFilmEventTypes]]). A `Place` node carries the events under `events`;
   *  anything that doesn't parse or doesn't hold events yields nothing. */
  private def parseEvents(json: JsValue): Seq[RawSlot] =
    (json \ "events").asOpt[Seq[JsValue]].getOrElse(Seq.empty).flatMap(parseEvent)

  private def parseEvent(ev: JsValue): Option[RawSlot] =
    for {
      title <- jsonText(ev \ "name")
      start <- (ev \ "startDate").asOpt[String]
      dt    <- TimeValue.of(OffsetDateTime.parse(start, IsoOffset).toLocalDateTime)
      url   <- (ev \ "url").asOpt[String].filter(_.nonEmpty)
    } yield RawSlot(
      eventTypes = JsonLdNodes.types(ev),
      title     = title,
      dateTime  = dt,
      url       = url,
      poster    = (ev \ "image").asOpt[String].filter(_.nonEmpty),
      runtimeMinutes = (ev \ "duration").asOpt[String].flatMap(runtimeOf)
    )

  /** How many events the place page renders at most; a page holding exactly
   *  this many has more behind it. */
  private[pl] val PageEventCap = 50
  private val FeedPageSize    = 100
  // A venue with more than 2,000 upcoming events is a feed ignoring `page`,
  // not a programme; stop rather than loop.
  private val MaxFeedPages    = 20

  private val BiletynaOrigin = "https://biletyna.pl"
  private val HallFilter     = """get_filter\s*=\s*(\{.*?\});""".r

  /** The feed records for a capped place page (empty when the page isn't
   *  full), paged until one comes back short. Throws when the page is full but
   *  names no hall, or the feed never ends: a venue silently cut at 50 events is the failure this exists to
   *  prevent, so it fails loudly instead. */
  private[pl] def remainingEvents(http: HttpFetch, page: BiletynaPlacePage, html: String): Seq[JsValue] =
    hallToPage(page, html).toSeq.flatMap { hall =>
      ListingPages.walkWhole(MaxFeedPages, s"${page.url}: event feed for hall ${hall.value} did not end after $MaxFeedPages pages")(
        hallFeedPage(http, page, hall, _))(_.lastOption.exists(_.size >= FeedPageSize)).flatten
    }

  /** The hall whose event feed holds the rest of a capped place page's events: None when the page is not full. A full
   *  page naming no hall fails -- a venue silently cut at 50 events is the failure the feed is read to prevent. */
  private def hallToPage(page: BiletynaPlacePage, html: String): Option[HallId] =
    Option.when(pageEventCount(html) >= PageEventCap) {
      HallFilter.findFirstMatchIn(html)
        .flatMap(m => (Json.parse(m.group(1)) \ "0" \ "hall_id").asOpt[Long]).map(HallId(_))
        .getOrElse(throw new IllegalStateException(s"${page.url} lists $PageEventCap events but names no hall to page the rest from"))
    }

  /** Page `feedPage` of `hall`'s event feed, on the place page's own host. Records none of which read (a renamed
   *  field, a new date format) throw: they would cut the venue at 50 again as surely as an error would. */
  private def hallFeedPage(http: HttpFetch, page: BiletynaPlacePage, hall: HallId, feedPage: Int): Seq[JsValue] = {
    val origin  = CinemaScraper.hostsOf(page.url).headOption.fold(BiletynaOrigin)(host => s"https://$host")
    readable(page, feedPage, feedRecords(page.url, HttpRead.page(http,
      s"$origin/ajax/events?params%5Bh%5D=${hall.value}&h=${hall.value}&ipp=$FeedPageSize&page=$feedPage")))
  }

  /** Event-feed page `feedPage`'s `records`, when any of them reads. */
  private def readable(page: BiletynaPlacePage, feedPage: Int, records: Seq[JsValue]): Seq[JsValue] = {
    if (records.nonEmpty && records.flatMap(parseFeedEvent).isEmpty)
      throw new IllegalStateException(s"${page.url}: none of the ${records.size} records on event-feed page $feedPage parse")
    records
  }

  // Every event the page lists, parseable or not — the cap counts them all.
  private def pageEventCount(html: String): Int =
    jsonLdNodes(html).map(json => (json \ "events").asOpt[JsArray].fold(0)(_.value.size)).sum

  /** One feed page's records: an object keyed by event id, or an array. A reply
   *  with `status: false` or without `events` is a failed read, not an empty page. */
  private[pl] def feedRecords(source: String, json: String): Seq[JsValue] = {
    val reply = Json.parse(json)
    if ((reply \ "status").asOpt[Boolean].contains(false))
      throw new IllegalStateException(s"$source: event feed answered status false: ${json.take(200)}")
    (reply \ "events").as[JsValue] match {
      case o: JsObject => o.values.toSeq
      case a: JsArray  => a.value.toSeq
      case other       => throw new IllegalStateException(s"$source: event feed's events is neither an object nor an array: $other")
    }
  }

  /** The feed's `category_id` for each schema.org `@type` the place page stamps
   *  on the same event — measured over every catalogued venue on 2026-09-26
   *  (1,526 events on both lists, every id mapping to exactly one type). An
   *  unknown id maps to no type, which [[isLiveEventType]] keeps. */
  private[pl] val EventTypeByCategory: Map[Int, String] = Map(
    14 -> "ScreeningEvent",
    3  -> "TheaterEvent", 37 -> "TheaterEvent", 38 -> "TheaterEvent",
    4  -> "MusicEvent",
    2  -> "ComedyEvent", 17 -> "ComedyEvent",
    7  -> "Event",
    13 -> "ChildrensEvent",
    36 -> "Festival",
  )

  private val FeedDateTime = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  private def parseFeedEvent(ev: JsValue): Option[RawSlot] =
    for {
      eventId <- (ev \ "event_id").asOpt[Long]
      title   <- jsonText(ev \ "artist_name")
      start   <- (ev \ "event_date").asOpt[String]
      dt      <- TimeValue.of(java.time.LocalDateTime.parse(start, FeedDateTime))
      film    <- (ev \ "v2_artist_seo_url").asOpt[String].filter(_.nonEmpty)
    } yield RawSlot(
      eventTypes = (ev \ "category_id").asOpt[Int].flatMap(EventTypeByCategory.get).toSeq,
      title     = title,
      dateTime  = dt,
      url       = s"$BiletynaOrigin$film?eid=$eventId#opis",
      // 0 is the feed's "no artwork", not a poster.
      poster    = (ev \ "thumb_file_id").asOpt[Long].filter(_ > 0).map(id => s"$BiletynaOrigin/file/get/id/$id"),
      format    = feedFormat(ev)
    )

  /** The feed's screen format ("2D", "3D") and version ("dubbing", "napisy", "lektor") as the format tokens
   *  every cinema uses; "0" is the feed's "not stated" and "oryginalny" the original-language track, neither a token. */
  private def feedFormat(ev: JsValue): List[String] =
    List(
      (ev \ "event_movie_format").asOpt[String].filter(_.matches("[23][dD]")).map(_.toUpperCase(java.util.Locale.ROOT)),
      (ev \ "event_movie_dubbing").asOpt[String].flatMap(VersionByFeedWord.get)
    ).flatten

  private val VersionByFeedWord = Map("dubbing" -> "DUB", "napisy" -> "NAP", "lektor" -> "LEK")
}

/** A biletyna hall id — the `h` its place page's `get_filter` names and its
 *  event feed is keyed by. */
opaque type HallId = Long
object HallId { def apply(value: Long): HallId = value; extension (x: HallId) def value: Long = x; given CanEqual[HallId, HallId] = CanEqual.derived }

/** A venue's biletyna place page (`https://biletyna.pl/<City>/<Venue>`). */
opaque type BiletynaPlacePage = String
object BiletynaPlacePage { def apply(url: String): BiletynaPlacePage = url; extension (x: BiletynaPlacePage) def url: String = x; given CanEqual[BiletynaPlacePage, BiletynaPlacePage] = CanEqual.derived }
