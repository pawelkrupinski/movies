package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale


import models.{Cinema, CinemaMovie, Movie, Showtime}
import play.api.libs.json.*
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{AgeRating, DetailFetchOutcome, FilmDetail, ScraperParse}
import services.titles.rules.TitleRuleKey
import services.titles.FormatTags
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead, JsonText, TimeValue}

class CinemaCityClient(http: HttpFetch, detailHttp: Option[HttpFetch] = None, titles: TitleNormalizer) {

  private val BaseApiUrl = CinemaCityClient.BaseApiUrl
  // Per-film detail-page fetch path. Defaults to `http`; the composition root
  // injects ONE CachingDetailFetch shared across every Cinema City location, so a
  // film's detail page is fetched once per chain per TTL instead of once per
  // location per pass. The live day-listing fetch stays on `http`.
  private val detailFetch: HttpFetch = detailHttp.getOrElse(http)
  private val FarFuture  = "2027-01-01"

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
    val datesUrl = s"$BaseApiUrl/dates/in-cinema/$cinemaId/until/$FarFuture?attr=&lang=pl_PL"
    (Json.parse(HttpRead.page(http, datesUrl)) \ "body" \ "dates").as[Seq[String]]
      .flatMap(d => TimeValue.of(LocalDate.parse(d)))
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
      val detail = CinemaCityClient.parseDetails(html)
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
    val body   = Json.parse(raw) \ "body"
    val films  = (body \ "films").as[JsArray].value
    val events = (body \ "events").as[JsArray].value

    // A malformed film or event is dropped on its own (asOpt), so one bad entry
    // can't fail — and endlessly retry — a whole day that otherwise parses.
    val info: Map[String, FilmInfo] = films.iterator.flatMap(filmInfo).toMap
    val slotsByFilm = events.iterator.flatMap(slotOf).toSeq

    SlotsToMovies.foldBlocks(slotsByFilm, _._1, slot => Seq(slot._2), distinctBy = SlotsToMovies.keepEvery, order = SlotsToMovies.MovieOrder.asGrouped) { (filmId, _, showtimes) =>
      info.get(filmId).map { fi =>
        CinemaMovie(
          movie       = Movie(CinemaCityClient.cleanTitle(fi.name, titles), fi.runtimeMinutes, fi.releaseYear, rawTitle = Some(fi.name)),
          cinema      = cinema,
          posterUrl   = fi.posterLink,
          filmUrl     = fi.filmLink,
          showtimes   = showtimes,
          externalIds = Map("cc" -> filmId),
          trailerUrl  = fi.trailerLink)
      }
    }
  }

  private def filmInfo(film: JsValue): Option[(String, FilmInfo)] =
    for {
      id   <- (film \ "id").asOpt[String]
      name <- (film \ "name").asOpt[String]
    } yield id -> FilmInfo(
      name           = name,
      posterLink     = (film \ "posterLink").asOpt[String].filter(_.nonEmpty),
      // the listing's own `videoLink` (a YouTube watch URL on 4875 of 5248 recorded films): the trailer without the page fetch
      trailerLink    = (film \ "videoLink").asOpt[String].filter(_.nonEmpty).flatMap(ScraperParse.youTubeWatchUrl),
      filmLink       = (film \ "link").asOpt[String].filter(_.nonEmpty),
      runtimeMinutes = (film \ "length").asOpt[Int],
      // releaseYear comes through as a String in the API (`"releaseYear":"2026"`);
      // asOpt[Int] silently fails on a String, so try String first.
      releaseYear    = (film \ "releaseYear").asOpt[String].flatMap(s => s.toIntOption)
        .orElse((film \ "releaseYear").asOpt[Int]))

  private def slotOf(event: JsValue): Option[(String, Showtime)] =
    for {
      filmId   <- (event \ "filmId").asOpt[String]
      dateTime <- TimeValue.of(LocalDateTime.parse((event \ "eventDateTime").as[String]))
    } yield filmId -> Showtime(
      dateTime,
      (event \ "bookingLink").asOpt[String].filter(_.nonEmpty),
      (event \ "auditorium").asOpt[String].filter(_.nonEmpty).map(CinemaCityClient.normalizeAuditorium),
      CinemaCityClient.formatOf((event \ "attributeIds").asOpt[Seq[String]].getOrElse(Seq.empty).toSet))
}

object CinemaCityClient {

  /** The screen-feature tokens we display, out of an event's kitchen-sink `attributeIds` (genre, 2d/3d,
   *  dubbed/subbed, IMAX, seating, age…): the picture and version first (a Ukrainian dub, `dubbed-lang-uk`, is `DUB-UA`,
   *  never the Polish `DUB`), then the room's extras the vocabulary badges (4DX, ScreenX, Dolby Atmos, the Barco laser projector, VIP). Seating (`recliners`) is no badge. */
  private[pl] def formatOf(attributes: Set[String]): List[String] =
    List(
      Option.when(attributes.contains("imax"))("IMAX"),
      Option.when(attributes.contains("3d"))("3D").orElse(Option.when(attributes.contains("2d"))("2D")),
      Option.when(attributes.contains("dubbed"))(if (attributes.contains("dubbed-lang-uk")) "DUB-UA" else "DUB").orElse(Option.when(attributes.contains("subbed"))("NAP"))
    ).flatten ++ RoomExtras.collect { case (attribute, token) if attributes.contains(attribute) => token }

  private val RoomExtras: List[(String, String)] =
    List(("4dx", "4DX"), ("screenx", "SCREENX"), ("dolby-atmos", "ATMOS"), ("laser-barco", "LASER"), ("vip", "VIP"))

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
    if (LanguageDubSuffixRe.findFirstIn(decorated).isDefined) decorated
    else FormatTags.stripFormatTags(decorated)
  }

  // A trailing foreign-language dub marker ("… ukraiński dubbing") — left whole
  // so it stays a distinct card rather than being half-stripped to a dangling
  // language word. Anchored to the end so an interior word never matches.
  private val LanguageDubSuffixRe =
    """(?i)\b(?:ukraiński|ukrainian)\s+(?:dubbing|napisy|lektor)\s*$""".r

  /** Per-film metadata parsed from the public film page. Countries used to
   *  live in a `<p>Produkcja: …</p>` line; cast/director/synopsis come from
   *  the page's embedded `var filmDetails = {…}` JSON blob, which carries
   *  the same shape the in-page React component renders from. */
  case class Details(
    synopsis:   Option[String],
    cast:       Seq[String],
    director:   Seq[String],
    countries:  Seq[String],
    genres:     Seq[String],
    trailerUrl: Option[String],
    ageRating:  Option[String]
  )

  object Details {
    val empty: Details = Details(None, Seq.empty, Seq.empty, Seq.empty, Seq.empty, None, None)
  }

  // Kinepolis' `auditorium` field returns names truncated to 5 chars without a
  // space — `Sala1`..`Sala9` for single-digit rooms, `Sal10`..`Sal18` for the
  // two-digit ones. Plaza's `auditorium` already comes through clean
  // (`Sala 1`, `Sala IMAX`), so non-matching input passes through unchanged.
  private val KinepolisShortRe = """^Sala?(\d+)$""".r

  def normalizeAuditorium(s: String): String = s match {
    case KinepolisShortRe(n) => s"Sala $n"
    case other               => other
  }

  // Embedded JS object: `var filmDetails = { ... };`. Single-line, JSON-valued.
  // The `(?s)` flag lets `.*?` span newlines if a future page wraps the
  // value; today it's a single line.
  private val FilmDetailsRe = """(?s)var\s+filmDetails\s*=\s*(\{.*?\})\s*;""".r

  // Fallback production-country line — `var filmDetails.releaseCountry` is
  // a single string ("USA"), while the page also renders a longer
  // `<p>Produkcja: Belgia, Francja, USA 2026</p>` line that's more reliable
  // for co-productions. We prefer that line; if it's missing we fall back
  // to `releaseCountry`.
  private val ProductionLineRe = """<p>Produkcja:\s*([^<]+?)\s*</p>""".r
  private val TrailingYearRe   = """\s+\d{4}\s*$""".r

  /** Parse the film-details page. Public for the spec. */
  def parseDetails(html: String): Details = {
    val js  = FilmDetailsRe.findFirstMatchIn(html).flatMap(m => JsonText.parsed(m.group(1)))
    val castRaw   = js.flatMap(j => (j \ "cast").asOpt[String]).filter(_.nonEmpty)
    val cast      = castRaw.map(s => tools.TextNormalization.dropTrailingPartialNameIfLong(s))
                      .toSeq.flatMap(ScraperParse.commaItems)
    val director  = js.flatMap(j => (j \ "directors").asOpt[String]).filter(_.nonEmpty)
                      .toSeq.flatMap(ScraperParse.commaItems)
    val synopsis  = js.flatMap(j => (j \ "synopsis").asOpt[String]).filter(_.nonEmpty)
      .map(tools.TextNormalization.stripHtml)
    val countries = parseCountries(html)
      .orElse(js.flatMap(j => (j \ "releaseCountry").asOpt[String]).filter(_.nonEmpty)
        .map(ScraperParse.commaItems))
      .getOrElse(Seq.empty)
    // `filmDetails.categoriesAttributes` is a list of English lowercase
    // genre tokens (`"comedy"`, `"drama"`, `"sci-fi"`). Map the common
    // ones onto the Polish labels TMDB/Filmweb use so all three sources
    // converge on the same spelling; unknown tokens get the empty list
    // (skip rather than guess at translation).
    val genres = js.flatMap(j => (j \ "categoriesAttributes").asOpt[JsArray])
      .map(_.value.toSeq).getOrElse(Seq.empty)
      .flatMap(_.asOpt[String]).filter(_.nonEmpty)
      .flatMap(token => CategoryToPolish.get(token.toLowerCase(Locale.ROOT)))
      .distinct
    // Trailer: `filmDetails.videoLink` is a single YouTube watch URL when the
    // film has a trailer. `mediaList[].url` for `type=="Video"` is the same
    // URL surfaced under the media-gallery shape; we read it as a fallback
    // for films where `videoLink` is empty but a Video entry exists.
    val videoLink = js.flatMap(j => (j \ "videoLink").asOpt[String]).filter(_.nonEmpty)
    val mediaVideo = js.flatMap { j =>
      (j \ "mediaList").asOpt[JsArray].flatMap(_.value
        .find(m => (m \ "type").asOpt[String].contains("Video"))
        .flatMap(m => (m \ "url").asOpt[String])
        .filter(_.nonEmpty))
    }
    val trailerUrl = videoLink.orElse(mediaVideo)
      .flatMap(ScraperParse.youTubeWatchUrl)
    // Polish age rating from `filmDetails.ageRestrictionName`: "na" means no
    // restriction (drop it — an unrated film stays unbadged), while "12-plus"
    // etc. carry the numeric core with a "-plus" suffix we strip to the bare
    // "12" before the shared `AgeRating.normalize` trims/placeholder-filters.
    val ageRating = js.flatMap(j => (j \ "ageRestrictionName").asOpt[String])
      .filterNot(_.equalsIgnoreCase("na"))
      .flatMap(name => AgeRating.normalize(name.stripSuffix("-plus")))
    Details(synopsis = synopsis, cast = cast, director = director, countries = countries, genres = genres, trailerUrl = trailerUrl, ageRating = ageRating)
  }

  /** Cinema City's `categoriesAttributes` tokens → the Polish labels TMDB
   *  and Filmweb use. Covers the common cases; unknown tokens drop rather
   *  than getting passed through verbatim (English in a Polish-language UI
   *  would look like a bug). Extend as new tokens appear on production
   *  films — `WriteCinemaCity` re-records the fixture against live data. */
  private val CategoryToPolish: Map[String, String] = Map(
    "action"      -> "Akcja",
    "adventure"   -> "Przygodowy",
    "animation"   -> "Animacja",
    "anime"       -> "Anime",
    "biography"   -> "Biograficzny",
    "comedy"      -> "Komedia",
    "concert"     -> "Koncert",
    "crime"       -> "Kryminał",
    "documentary" -> "Dokumentalny",
    "drama"       -> "Dramat",
    "family"      -> "Familijny",
    "fantasy"     -> "Fantasy",
    "history"     -> "Historyczny",
    "horror"      -> "Horror",
    "musical"     -> "Musical",
    "music"       -> "Muzyczny",
    "mystery"     -> "Tajemnica",
    "opera"       -> "Opera",
    "romance"     -> "Romans",
    "sci-fi"      -> "Sci-Fi",
    "scifi"       -> "Sci-Fi",
    "sport"       -> "Sportowy",
    "thriller"    -> "Thriller",
    "war"         -> "Wojenny",
    "western"     -> "Western"
  )

  /** Extract production-country list from the `<p>Produkcja: …</p>` line.
   *  Returns None when the line is absent so the caller can decide whether
   *  to fall back to `filmDetails.releaseCountry`. */
  private[cinemas] def parseCountries(html: String): Option[Seq[String]] =
    ProductionLineRe.findFirstMatchIn(html).map { m =>
      TrailingYearRe.replaceFirstIn(m.group(1), "").trim
    }.filter(_.nonEmpty).map(ScraperParse.commaItems)
}
