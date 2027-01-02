package services.cinemas.pl

import java.time.LocalDate


import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{DetailFetchOutcome, FilmDetail, ScraperParse, SiteFilmId, ScrapeClock}
import services.titles.rules.TitleRuleKey
import services.titles.FormatTags
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}

class CinemaCityClient(http: HttpFetch, detailHttp: Option[HttpFetch] = None, titles: TitleNormalizer) {

  private val BaseApiUrl = CinemaCityClient.BaseApiUrl
  // Per-film detail-page fetch path. Defaults to `http`; the composition root
  // injects ONE CachingDetailFetch shared across every Cinema City location, so a
  // film's detail page is fetched once per chain per TTL instead of once per
  // location per pass. The live day-listing fetch stays on `http`.
  private val detailFetch: HttpFetch = detailHttp.getOrElse(http)
  // The day list's `until` bound, which asks for every day on sale: a day that never comes. It was 2027-01-01, and that
  // day the API listed no day for any venue (an answer like a dormant cinema's). Fixed rather than counted from today,
  // so the request, and the recording that answers it, is the same every day.
  private val OpenEnded  = "2099-12-31"

  // Returns BARE movies (showtimes + listing fields + the per-film detail-page
  // URL as filmUrl); the per-venue CinemaCityScraper enqueues an EnrichDetails
  // task that calls `fetchFilmDetail` for countries/genres/synopsis/cast/
  // director/trailer.
  def fetch(cinemaId: CinemaCityId, cinema: Cinema): Seq[CinemaMovie] =
    mergeDays(dates(cinemaId).flatMap(d => fetchDay(cinemaId, cinema, d)))

  /** The cinema's available screening dates = the chunk keys. A well-formed
   *  empty `dates` list is a venue with nothing scheduled (an empty plan); a
   *  failed fetch or an unparseable body THROWS, so the planner publishes the
   *  scrape as failed (red, with its cause) instead of as empty. */
  def dates(cinemaId: CinemaCityId): Seq[LocalDate] = {
    val datesUrl = s"$BaseApiUrl/dates/in-cinema/$cinemaId/until/$OpenEnded?attr=&lang=pl_PL"
    Json.parse(HttpRead.page(http, datesUrl)).as[CinemaCityWire.DatesResponse].dates
      .flatMap(ScrapeClock.isoDate)
  }

  /** One day's film-events response → that day's films (bare, with that day's
   *  showtimes). A throw reschedules just this day's chunk task. */
  def fetchDay(cinemaId: CinemaCityId, cinema: Cinema, date: LocalDate): Seq[CinemaMovie] =
    parseDay(HttpRead.page(http, s"$BaseApiUrl/film-events/in-cinema/$cinemaId/at-date/$date?attr=&lang=pl_PL"), cinema)

  /** Merge per-day films by Cinema City film id (externalIds "cc"), concatenating
   *  + sorting their showtimes — the cross-day fold the old whole-venue scrape did
   *  (deterministic by id; the film metadata is the first row's in `movies`' order,
   *  which `CinemaCityScraper.reduceChunks` takes from its chunk map, not by day). */
  def mergeDays(movies: Seq[CinemaMovie]): Seq[CinemaMovie] =
    SlotsToMovies.mergeMovies(movies, m => m.externalIds.getOrElse("cc", m.movie.title),
      distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.byKey)

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's film-page URL (Cinema City's `link`). Goes through the shared
   *  `detailFetch` so a film's page is fetched once per chain per TTL.
   *
   *  None on a TRANSIENT failure so the task stays stale and is retried next
   *  tick. A 404/410 escapes instead: a film whose page the chain has taken down
   *  after its run must be stamped, not retried every minute forever — see
   *  [[DetailFetchOutcome]]. */
  def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.page(detailFetch, ref).map { html =>
      val detail = CinemaCityFilmPage.parseDetails(html)
      FilmDetail(
        synopsis   = detail.synopsis,
        cast       = detail.cast,
        director   = detail.director,
        countries  = detail.countries,
        genres     = detail.genres,
        trailerUrl = detail.trailerUrl,
        ageRating  = detail.ageRating
      )
    }

  private case class FilmInfo(
    name:           String,
    posterLink:     Option[String],
    trailerLink:    Option[String],
    filmLink:       Option[String],
    runtimeMinutes: Option[Int],
    releaseYear:    Option[Int]
  )

  /** Parse ONE day's `film-events` response into that day's bare movies: title/
   *  runtime/year/poster + the film-page link as filmUrl (the detail ref).
   *  Countries/genres/synopsis/cast/director/trailer are NOT in this JSON — they
   *  come from the per-film page via `fetchFilmDetail` (deferred). A body that
   *  doesn't parse THROWS, which reschedules just this day's chunk — it is a
   *  failed read, not a day with nothing on (`films: []`). */
  private def parseDay(raw: String, cinema: Cinema): Seq[CinemaMovie] = {
    val day = Json.parse(raw).as[CinemaCityWire.DayResponse]

    // A malformed film or event was dropped on its own while decoding, so one bad entry
    // can't fail — and endlessly retry — a whole day that otherwise parses.
    val info: Map[SiteFilmId, FilmInfo] = day.films.iterator.flatMap(filmInfo).toMap
    val slotsByFilm = day.events.iterator.flatMap(slotOf).toSeq

    SlotsToMovies.foldBlocks(slotsByFilm, _._1, slot => Seq(slot._2), distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.asGrouped) { (filmId, _, showtimes) =>
      info.get(filmId).map { fi =>
        CinemaMovie(
          movie       = Movie(CinemaCityClient.cleanTitle(fi.name, titles), fi.runtimeMinutes, fi.releaseYear, rawTitle = Some(fi.name)),
          cinema      = cinema,
          posterUrl   = fi.posterLink,
          filmUrl     = fi.filmLink,
          showtimes   = showtimes,
          externalIds = Map("cc" -> filmId.value),
          trailerUrl  = fi.trailerLink)
      }
    }
  }

  private def filmInfo(film: CinemaCityWire.Film): Option[(SiteFilmId, FilmInfo)] =
    for
      id   <- film.id
      name <- film.name
    yield id -> FilmInfo(
      name           = name,
      posterLink     = film.posterLink.filter(_.nonEmpty),
      // the listing's own `videoLink` (a YouTube watch URL on 4875 of 5248 recorded films): the trailer without the page fetch
      trailerLink    = film.videoLink.filter(_.nonEmpty).flatMap(ScraperParse.youTubeWatchUrl),
      filmLink       = film.link.filter(_.nonEmpty),
      runtimeMinutes = film.length,
      releaseYear    = film.releaseYear)

  private def slotOf(event: CinemaCityWire.Event): Option[(SiteFilmId, Showtime)] =
    for
      filmId   <- event.filmId
      dateTime <- ScraperParse.isoDateTime(event.eventDateTime.getOrElse(throw new NoSuchElementException("event without eventDateTime")))
    yield filmId -> Showtime(
      dateTime,
      event.bookingLink.filter(_.nonEmpty),
      event.auditorium.filter(_.nonEmpty).map(CinemaCityClient.normalizeAuditorium),
      CinemaCityClient.formatOf(event.attributes.getOrElse(Seq.empty).toSet))
}

object CinemaCityClient {

  /** The screen-feature tokens we display, out of an event's kitchen-sink `attributeIds` (genre, 2d/3d,
   *  dubbed/subbed, IMAX, seating, age…): the picture and version first (a Ukrainian dub, `dubbed-lang-uk`, is `DUB-UA`,
   *  never the Polish `DUB`), then the room's extras the vocabulary badges (4DX, ScreenX, Dolby Atmos, VIP). Seating (`recliners`) is no badge, nor is `laser-barco`: the Barco laser projector
   *  is on ~85% of showtimes in every cinema, so it tells the viewer nothing (the owner, 2026-12-15). */
  private[pl] def formatOf(attributes: Set[String]): List[String] =
    List(
      Option.when(attributes.contains("imax"))("IMAX"),
      Option.when(attributes.contains("3d"))("3D").orElse(Option.when(attributes.contains("2d"))("2D")),
      Option.when(attributes.contains("dubbed"))(if attributes.contains("dubbed-lang-uk") then "DUB-UA" else "DUB").orElse(Option.when(attributes.contains("subbed"))("NAP"))
    ).flatten ++ RoomExtras.collect { case (attribute, token) if attributes.contains(attribute) => token }

  private val RoomExtras: List[(String, String)] =
    List(("4dx", "4DX"), ("screenx", "SCREENX"), ("dolby-atmos", "ATMOS"), ("vip", "VIP"))

  /** The quickbook data-API base. Public so the 1:N `CinemaCityScraper`
   *  wrapper can derive its `scrapeHosts` from the same string the client
   *  fetches with. */
  val BaseApiUrl = "https://www.cinema-city.pl/pl/data-api-service/v1/quickbook/10103"

  /** Strip event/cycle decoration so a decorated screening collapses onto the
   *  same Movie — and enriches off the same clean title — as the regular run:
   *  "Ladies Night - X" (ladies' night), "X - powrót do kin" (re-release),
   *  "Kolekcja Mamoru Hosody: X" (anime retrospective).
   *
   *  The strip now lives in the editable rule set under the "cinema-city" key
   *  (see TitleRules); this delegates so the behaviour stays unit-testable
   *  here and documents the chain's rule key. Production cleaning happens
   *  centrally in `MovieCache.recordCinemaScrape`.
   *
   *  On top of the editable strips we also peel the trailing screen-format /
   *  version tag Cinema City bakes into `film.name` ("Afrykanska Przygoda 3D
   *  IMAX", "500 mil (lektor)") — the same tokens already ride each
   *  `Showtime.format`, so dropping them lets the format-decorated entry collapse
   *  onto the plain film and enrich off one title. A foreign-language dub
   *  ("Odyseja ukraiński dubbing") is a genuinely separate Ukrainian-language
   *  screening, NOT a format variant: stripping only the trailing "dubbing" would
   *  leave a dangling "ukraiński", so that variant is left whole. */
  def cleanTitle(name: String, titles: TitleNormalizer): String = {
    val decorated = titles.cinemaClean(TitleRuleKey("cinema-city"), name)
    if LanguageDubSuffixRe.findFirstIn(decorated).isDefined then decorated
    else FormatTags.stripFormatTags(decorated)
  }

  // A trailing foreign-language dub marker ("… ukraiński dubbing") — left whole
  // so it stays a distinct card rather than being half-stripped to a dangling
  // language word. Anchored to the end so an interior word never matches.
  private val LanguageDubSuffixRe =
    """(?i)\b(?:ukraiński|ukrainian)\s+(?:dubbing|napisy|lektor)\s*$""".r

  // Kinepolis' `auditorium` field returns names truncated to 5 chars without a
  // space — `Sala1`..`Sala9` for single-digit rooms, `Sal10`..`Sal18` for the
  // two-digit ones. Plaza's `auditorium` already comes through clean
  // (`Sala 1`, `Sala IMAX`), so non-matching input passes through unchanged.
  private val KinepolisShortRe = """^Sala?(\d+)$""".r

  def normalizeAuditorium(s: String): String = s match {
    case KinepolisShortRe(n) => s"Sala $n"
    case other               => other
  }
}
