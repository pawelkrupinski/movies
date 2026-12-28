package controllers

import tools.LibraryEquality.given

import java.time.{LocalDate, LocalDateTime}

import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer

import models.*
import play.api.Logging
import services.readmodel.WebReadModel

// What the listing IS, apart from how a request asks for it: the schedules the web serves,
// read from the read model. A file of its own because the convergence legs read their
// verdicts through it (e2e dependsOn web), so `.github/convergence-paths.txt` names it and
// what it reaches — not the controller, its views, or anything else of the web.

case class CinemaShowtimes(cinema: Cinema, showtimes: Seq[Showtime])

case class FilmSchedule(
                         movie: Movie,
                         posterUrl: Option[String],
                         synopsis: Option[String],
                         cast: Seq[String],
                         director: Seq[String],
                         cinemaFilmUrls: Seq[(Cinema, String)],
                         showings: Seq[(LocalDate, Seq[CinemaShowtimes])],
                         // The fully-resolved metadata document this schedule was built from —
                         // ratings, poster fallbacks, original title, trailers. Replaces the
                         // old `Option[MovieRecord]`: the web no longer holds MovieRecords.
                         resolved: ResolvedMovie,
                         // This film's `/{city}/movie/{slug}` address, assigned over the whole
                         // corpus by `FilmSlugs` so two same-titled films get one each. `None`
                         // only for a title that folds to no usable slug — `FilmHref` answers
                         // those with the legacy query form. Carried on the schedule rather
                         // than re-derived per call site so the card link, the canonical
                         // og:url, the sitemap and the JSON-LD can't disagree.
                         slug: Option[String],
                         // The day, in the city's zone, this schedule was cut against: what
                         // "upcoming" meant, and the year its date labels are read from
                         // (`CardFormat.date`). From the service's clock, never the system's.
                         asOf: LocalDate
                       ) {
  /** [[cinemaFilmUrls]] a page may link — the http(s) ones ([[WebHref]]); every
   *  real listing's whole list. */
  lazy val linkableCinemaFilmUrls: Seq[(Cinema, WebHref)] =
    cinemaFilmUrls.flatMap { case (cinema, url) => WebHref.of(url).map(cinema -> _) }

  /** This schedule cut to the `days` days from `today` on, or `None` when none of its showings falls in them. */
  def within(today: LocalDate, days: Int): Option[FilmSchedule] = {
    val limit = today.plusDays(days.toLong)
    val kept  = showings.filter { case (date, _) => !date.isBefore(today) && date.isBefore(limit) }
    if kept.isEmpty then None else Some(copy(showings = kept))
  }

  /** Whether any of its showings falls on `date`. */
  def showsOn(date: LocalDate): Boolean = showings.exists(_._1 == date)

  /** [[posterUrl]] when a page may load it ([[WebHref]]). */
  lazy val posterHref: Option[WebHref] = posterUrl.flatMap(WebHref.of)

  /** What the search matches besides the title ([[SearchTitles]]): once per schedule, which is
   *  reused render after render, rather than folding spellings per card per request. */
  lazy val searchTitles: Seq[String] = SearchTitles.of(movie.title, resolved.originalTitle, resolved.searchTitles)

  /** The resolved fallback posters a page may load ([[WebHref]]), in their order. */
  lazy val fallbackPosterHrefs: Seq[WebHref] = resolved.fallbackPosterUrls.flatMap(WebHref.of)

  // Hashed once per schedule, not per lookup: it keys the card cache (`FilmCardFragments`)
  // on every listing render, a deep hash of every showtime, and a reused schedule
  // (`MovieControllerService.Built`) is the same immutable object render after render.
  override lazy val hashCode: Int = scala.util.hashing.MurmurHash3.caseClassHash(this)
}

/** A film [[MovieControllerService.servedFilms]] finds a city listing: its resolved movie, its corpus-wide slug
 *  (`FilmSchedule.slug`), and whether it shows on the day asked about. */
final case class ServedFilm(resolved: ResolvedMovie, slug: Option[String], showsOnDay: Boolean)

/**
 * Builds the per-city [[FilmSchedule]] view from the denormalised read model:
 * this city's [[CityScreening]] documents joined to their [[ResolvedMovie]]. The web
 * never touches the `movies` collection or a MovieRecord — the merge already
 * happened at projection time.
 */
open class MovieControllerService(
  readModel: WebReadModel,
  // What "now" is when a caller does not say: which showtimes are still upcoming.
  clock: java.time.Clock
) extends Logging {

  /** The current instant, on [[clock]]. */
  def now(): java.time.Instant = clock.instant()

  /** The current wall-clock time in `city`'s own zone, on [[clock]]. */
  def nowIn(city: City): LocalDateTime = venueClock.nowIn(city)
  private val venueClock = new models.VenueClock(clock)

  def toSchedules(city: City): Seq[FilmSchedule] =
    toSchedules(city, nowIn(city))

  /** Every OTHER city of `city`'s country with an upcoming showing of `schedule`'s film right
   *  now — what a film page needs to link directly to its sibling-city
   *  near-duplicates (`/{city}/movie/{slug}`), which used to be reachable only
   *  through the sitemap and nothing else. Same [[StartedShowtimeCut]]
   *  [[schedulesFor]] applies, checked per city instead of building each
   *  city's whole schedule. */
  def citiesShowing(schedule: FilmSchedule, city: City): Seq[City] =
    citiesShowing(schedule.resolved._id, city, city.country, nowIn(city))

  /** [[citiesShowing]] of `filmId` at `excluding`'s wall clock `now`, among `country`'s cities. */
  def citiesShowing(filmId: CardId, excluding: City, country: Country, now: LocalDateTime): Seq[City] = {
    val film    = Set(filmId)
    // `now` is `excluding`'s wall clock; each sibling city judges on its own (the US spans six zones).
    val instant = now.atZone(excluding.zoneId)
    country.allSorted.filter { c =>
      c != excluding && {
        val cut = StartedShowtimeCut(c, instant.withZoneSameInstant(c.zoneId).toLocalDateTime)
        readModel.screeningsOfFilms(c.slug, film).exists { sc =>
          val venueCut = MovieControllerService.cinemaByName(sc.cinema).fold(cut.latest)(cut.at)
          sc.showtimes.exists(_.dateTime.isAfter(venueCut))
        }
      }
    }
  }

  /** Overload with an injectable `now` so tests can pin the clock to a fixture's
   * capture date. Scoped to `city`: `readModel.screeningsForCity` already
   * returns only this city's cinemas' screenings, so a film playing only
   * elsewhere drops out here.
   *
   * Ordering-tolerant join: a screening document whose `ResolvedMovie` hasn't landed
   * yet (the movie-before-screenings write order can still be observed in the
   * reverse order over two independent change streams) simply contributes
   * nothing until the movie document arrives — no half-rendered card. */
  def toSchedules(city: City, now: LocalDateTime): Seq[FilmSchedule] =
    schedulesFor(city, readModel.screeningsForCity(city.slug), now)

  /** The schedules of ONLY the films with these ids, in [[toSchedules]]' order — the
   *  same join over the same rows, minus every film the caller did not ask for. A
   *  request for one film used to build the whole city's list and pick its own out
   *  of it: 2,000 joins for one card, ~4 ms a request on a 2,000-card city. */
  private[controllers] def schedulesFor(city: City, filmIds: Set[CardId]): Seq[FilmSchedule] =
    schedulesFor(city, readModel.screeningsOfFilms(city.slug, filmIds), nowIn(city))

  private def schedulesFor(city: City, cityScreenings: Seq[CityScreening], now: LocalDateTime): Seq[FilmSchedule] = {
    // `Showtime.isUpcoming(now)` is `dateTime.isAfter(now.minus(Grace))`: the cutoffs once,
    // not a fresh LocalDateTime per showtime of the city (54k on New York) — one per venue
    // clock, for the venues across a zone line from their city.
    val cutoff = StartedShowtimeCut(city, now)
    val asOf   = now.toLocalDate
    // Grouped in a pre-sized mutable map rather than `groupBy`, whose persistent HashMap
    // copied nodes on every insert: ~1.7 MB a New York render, for 2,600 rows.
    val byFilm = new java.util.HashMap[CardId, Vector[CityScreening]](cityScreenings.size * 2)
    cityScreenings.foreach(sc => byFilm.merge(sc.filmId, Vector(sc), _ ++ _))
    val films = ArrayBuffer.empty[(LocalDateTime, FilmSchedule)]
    byFilm.forEach((filmId, screenings) => scheduleOf(city, filmId, screenings, asOf, cutoff).foreach(films += _))
    films.sortInPlaceWith(MovieControllerService.earlierInListing)
    films.iterator.map(_._2).toList
  }

  /** The films [[toSchedules]] would list for `city` at `now`, in its order, each with whether it shows on `day` —
   *  read from the rows alone: no schedule built, the schedule cache neither read nor filled. What the served-film
   *  gauges count ([[WebMovieMetrics]]), every city of the country every minute: through [[toSchedules]] that sweep
   *  rebuilt most of the US's 46,863 schedules a minute (its 10,000-entry cache holds a fifth of them) and evicted
   *  what the pages had cached. Same [[StartedShowtimeCut]], same venues and same join as [[schedulesFor]]. */
  def servedFilms(city: City, now: LocalDateTime, day: LocalDate): Seq[ServedFilm] = {
    val upcoming = MovieControllerService.upcomingByFilm(readModel.screeningsForCity(city.slug), StartedShowtimeCut(city, now), day)
    val films    = ArrayBuffer.empty[(LocalDateTime, ServedFilm)]
    upcoming.forEach { (filmId, seen) =>
      readModel.movie(filmId).foreach(resolved =>
        films += seen.earliest -> ServedFilm(resolved, readModel.filmSlugs.slugFor(resolved._id), seen.onDay))
    }
    films.sortInPlaceWith((a, b) => MovieControllerService.listedBefore(a._1, a._2.resolved, b._1, b._2.resolved))
    films.iterator.map(_._2).toList
  }

  /** One film's schedule in `city` with its earliest upcoming showtime: the one built
   *  before when it [[Built.stillHolds]], else built afresh. `None` while its
   *  `ResolvedMovie` has not landed, or once nothing of it is upcoming here. */
  private def scheduleOf(city: City, filmId: CardId, screenings: Vector[CityScreening], asOf: LocalDate,
                         cutoff: StartedShowtimeCut): Option[(LocalDateTime, FilmSchedule)] =
    readModel.movie(filmId).flatMap { resolved =>
      val key   = (city.slug, filmId)
      Option(built.getIfPresent(key))
        .filter(_.stillHolds(screenings, resolved, asOf, cutoff, readModel.filmSlugs.slugFor(resolved._id)))
        .map(prior => (prior.earliest, prior.schedule))
        .orElse(buildSchedule(city, key, screenings, resolved, asOf, cutoff))
    }

  private def buildSchedule(city: City, key: (CitySlug, CardId), screenings: Vector[CityScreening], resolved: ResolvedMovie,
                            asOf: LocalDate, cutoff: StartedShowtimeCut): Option[(LocalDateTime, FilmSchedule)] = {
    val byDate = MovieControllerService.showingsByDate(screenings, cutoff)
    // A film with no future showing in this city drops out of its list view (its
    // documents stay in the store); one with any is ordered by its earliest.
    for
      (_, firstDay) <- byDate.headOption
      earliest      <- firstDay.iterator.flatMap(_.showtimes.headOption).map(_.dateTime).minOption
    yield {
      val cinemaFilmUrls: Seq[(Cinema, String)] =
        screenings
          .flatMap(sc => MovieControllerService.cinemaByName(sc.cinema).flatMap(c => sc.filmUrl.map(c -> _)))
          .sortBy(_._1.displayName)
      val schedule = filmSchedule(resolved, cinemaFilmUrls, byDate, city, asOf)
      val upcoming = cutoff.earliest(byDate.iterator.flatMap(_._2).flatMap(run => run.showtimes.headOption.map(run.cinema -> _.dateTime)))
      built.put(key, Built(screenings, resolved, asOf, earliest, upcoming, schedule))
      (earliest, schedule)
    }
  }

  /** A film's schedule as last built for a city, and what it was built from.
   *
   *  WHY. Every render of a listing rebuilt every film's schedule from the read model —
   *  8 MB a render on New York — while between two renders almost every film is
   *  unchanged. A schedule is a pure function of its film's rows, its resolved
   *  metadata, the city, the day, its corpus-wide slug and which showtimes are still
   *  upcoming; [[stillHolds]] checks every one of them, so a reused schedule is the one
   *  a rebuild would produce. The read model replaces a row or a movie document on any
   *  write rather than mutating it, so "the same object" is "unchanged". */
  private final case class Built(rows: Vector[CityScreening], resolved: ResolvedMovie, asOf: LocalDate,
                                 earliest: LocalDateTime, upcoming: StartedShowtimeCut.Earliest, schedule: FilmSchedule) {
    def stillHolds(current: Vector[CityScreening], currentResolved: ResolvedMovie, today: LocalDate,
                   cutoff: StartedShowtimeCut, slug: Option[String]): Boolean =
      (resolved eq currentResolved) && asOf == today &&
        // No showtime has lapsed since: each venue's earliest one is still upcoming on its own
        // clock, so all are — and the cutoff only moves forward, so none has become upcoming either.
        cutoff.noneLapsed(upcoming) &&
        schedule.slug == slug &&
        rows.size == current.size && sameRows(current)

    // Every row still one of `current`'s, by identity — an indexed loop and a tail-recursive scan rather than
    // `forall`/`exists`, whose closures were a fifth of what a sitemap allocated (it
    // checks every film of every city).
    private def sameRows(current: Vector[CityScreening]): Boolean = {
      var i = 0
      while i < rows.length && holds(current, rows(i), 0) do i += 1
      i == rows.length
    }

    @tailrec private def holds(current: Vector[CityScreening], row: CityScreening, from: Int): Boolean =
      from < current.length && ((current(from) eq row) || holds(current, row, from + 1))
  }

  private val built: com.github.benmanes.caffeine.cache.Cache[(CitySlug, CardId), Built] =
    tools.BoundedCache.ofSize(MovieControllerService.BuiltSchedules)
      .build[(CitySlug, CardId), Built]()

  /** Assemble a [[FilmSchedule]] from a resolved movie + its (possibly empty)
   *  showings. Shared by the live `toSchedules` join and the deep-link
   *  resilience fallback ([[FilmDeepLinks]]), so both materialise the schedule identically. */
  private[controllers] def filmSchedule(resolved: ResolvedMovie,
                           cinemaFilmUrls: Seq[(Cinema, String)],
                           showings: Seq[(LocalDate, Seq[CinemaShowtimes])],
                           city: City,
                           asOf: LocalDate): FilmSchedule =
    FilmSchedule(
      movie = Movie(resolved.title, resolved.runtimeMinutes, resolved.releaseYear, countries = resolved.countries, genres = resolved.genres),
      posterUrl = resolved.posterUrl,
      synopsis = resolved.synopsisFor(city),
      cast = resolved.cast,
      director = resolved.directors,
      cinemaFilmUrls = cinemaFilmUrls,
      showings = showings,
      // As the city's country serves it: no Filmweb outside Poland, on any surface.
      resolved = resolved.servedIn(city.country),
      slug = readModel.filmSlugs.slugFor(resolved._id),
      asOf = asOf
    )
}

object MovieControllerService {

  /** How many (city, film) schedules [[MovieControllerService]] keeps for reuse: every
   *  film of the busiest cities several times over. A New York schedule set is ~4 MB. */
  val BuiltSchedules: Long = 10_000
  /** Above this many showtimes on one page, the day carousel's clone-and-slide
   *  preview (`day-carousel.js` `buildDayColumn`, cloning the whole `#film-grid` to
   *  build a sliding neighbour-day preview) costs enough DOM-cloning that a
   *  swipe visibly stutters on a phone — Salt Lake City (28k showtimes, 40
   *  cinemas) measured ~17.5k DOM nodes per clone, two clones per swipe.
   *  `ListingHtml.render` stamps `isLargeCity` onto `#view-root` as
   *  `data-large-city`, and `js/shared/` skips straight to an in-place
   *  re-filter instead of cloning + animating when it's set. Desktop is
   *  unaffected — the carousel's slide/clone already only runs behind
   *  `pointer: coarse`. */
  val LargeCityShowtimeThreshold = 10000

  /** The venues of `city` its lists hold, as of the instant `schedules` were cut at: the one decision the web page, its
   *  filter and `/api/cinemas` (iOS and Android) share, so the three never disagree ([[ListedVenues]]). */
  def listedVenues(city: City, schedules: Seq[FilmSchedule]): ListedVenues =
    ListedVenues.of(city, schedules.iterator.flatMap(_.showings).flatMap(_._2).filter(_.showtimes.nonEmpty).map(_.cinema).toSet)

  /** Total individual showtimes across every film/date/cinema in `schedules` —
   *  the size the day carousel actually has to clone per swipe. */
  def totalShowtimes(schedules: Seq[FilmSchedule]): Int = {
    // Counted in a plain Int rather than `.map(...).sum`, which boxed every count.
    var total = 0
    for film <- schedules; (_, cinemas) <- film.showings; cinema <- cinemas do total += cinema.showtimes.size
    total
  }

  /** Does any showtime on any day of `schedules` screen in IMAX? The Filtry
   *  panel offers its "IMAX only" checkbox only then -- in a city without an
   *  IMAX screen the filter could only ever blank the listing. */
  def hasImaxShowtime(schedules: Seq[FilmSchedule]): Boolean =
    // Nested `exists` rather than an iterator chain, which allocated an iterator per
    // list it crossed: 1.6 MB a New York render, for one boolean.
    schedules.exists(_.showings.exists(_._2.exists(_.showtimes.exists(_.format.contains("IMAX")))))

  /** Earliest showtime, then title, then film id — a total order, so two same-titled films
   *  tied on their earliest showing never take the grouping map's iteration order, which moves
   *  with the city's row count. Compared field by field, not as a tuple built per comparison. */
  private def earlierInListing(a: (LocalDateTime, FilmSchedule), b: (LocalDateTime, FilmSchedule)): Boolean =
    listedBefore(a._1, a._2.resolved, b._1, b._2.resolved)

  /** The listing's order of two films by their earliest upcoming showtime and resolved movie (a schedule's title is
   *  its resolved movie's). */
  private def listedBefore(aEarliest: LocalDateTime, a: ResolvedMovie, bEarliest: LocalDateTime, b: ResolvedMovie): Boolean = {
    val byTime = aEarliest.compareTo(bEarliest)
    if byTime != 0 then byTime < 0
    else {
      val byTitle = a.title.compareTo(b.title)
      if byTitle != 0 then byTitle < 0 else a._id.value.compareTo(b._id.value) < 0
    }
  }

  /** A film's upcoming showtimes in a city, as far as [[servedFilms]] reads them: the earliest, and whether one is on its day. */
  private final class Upcoming { var earliest: LocalDateTime = LocalDateTime.MAX; var onDay: Boolean = false }
  private val NewUpcoming: java.util.function.Function[CardId, Upcoming] = _ => new Upcoming

  /** Each film's [[Upcoming]] among `screenings`: [[upcomingPerCinema]]'s showtimes (a known venue's, after its cut), folded. */
  private def upcomingByFilm(screenings: Seq[CityScreening], cutoff: StartedShowtimeCut, day: LocalDate): java.util.HashMap[CardId, Upcoming] = {
    val byFilm = new java.util.HashMap[CardId, Upcoming](screenings.size * 2)
    // The day as two instants, not a LocalDate made per showtime to compare with it.
    val (dayStart, dayEnd) = (day.atStartOfDay, day.plusDays(1).atStartOfDay)
    screenings.foreach(sc => cinemaByName(sc.cinema).foreach { cinema =>
      val venueCut = cutoff.at(cinema)
      sc.showtimes.foreach { st =>
        val at = st.dateTime
        if at.isAfter(venueCut) then noteUpcoming(byFilm, sc.filmId, at, !at.isBefore(dayStart) && at.isBefore(dayEnd))
      }
    })
    byFilm
  }

  private def noteUpcoming(byFilm: java.util.HashMap[CardId, Upcoming], filmId: CardId, at: LocalDateTime, onDay: Boolean): Unit = {
    val seen = byFilm.computeIfAbsent(filmId, NewUpcoming)
    if at.isBefore(seen.earliest) then seen.earliest = at
    seen.onDay = seen.onDay || onDay
  }

  /** One film's upcoming showtimes in this city, by date and then by cinema: dates
   *  ascending, a date's cinemas by their earliest showtime that day with
   *  `displayName` breaking ties (the "Kino Malta vs Kino Meduza" snapshot-flake fix),
   *  each cinema's showtimes by time.
   *
   *  Built by sorting each cinema's showtimes ONCE and cutting them into per-date
   *  runs, rather than regrouping (cinema, showtime) tuples by date and again by
   *  cinema: on a New-York-sized city that was 25 MB of tuples, maps and orderings per
   *  render, where this is an array per cinema and a `CinemaShowtimes` per run. */
  private def showingsByDate(screenings: Seq[CityScreening], cutoff: StartedShowtimeCut): Seq[(LocalDate, Seq[CinemaShowtimes])] = {
    val perCinema = upcomingPerCinema(screenings, cutoff)
    if perCinema.isEmpty then Nil else byDay(dateRuns(perCinema))
  }

  /** Each cinema's upcoming showtimes. A cinema can carry the film on more than one row; its showtimes merge, in row order. */
  private def upcomingPerCinema(screenings: Seq[CityScreening], cutoff: StartedShowtimeCut): java.util.LinkedHashMap[Cinema, ArrayBuffer[Showtime]] = {
    val perCinema = new java.util.LinkedHashMap[Cinema, ArrayBuffer[Showtime]]()
    for sc <- screenings; cinema <- cinemaByName(sc.cinema); venueCut = cutoff.at(cinema); st <- sc.showtimes do
      if st.dateTime.isAfter(venueCut) then { val _ = perCinema.computeIfAbsent(cinema, _ => ArrayBuffer.empty).addOne(st) }
    perCinema
  }

  /** Every cinema's per-date runs, in the listing's order ([[runBefore]]). */
  private def dateRuns(perCinema: java.util.LinkedHashMap[Cinema, ArrayBuffer[Showtime]]): ArrayBuffer[(LocalDate, CinemaShowtimes)] = {
    val runs = ArrayBuffer.empty[(LocalDate, CinemaShowtimes)]
    perCinema.forEach((cinema, showtimes) => cutIntoDates(cinema, showtimes, runs))
    runs.sortInPlaceWith(runBefore)
  }

  /** One cinema's showtimes sorted ONCE and cut into per-date runs, appended to `runs`. */
  private def cutIntoDates(cinema: Cinema, showtimes: ArrayBuffer[Showtime], runs: ArrayBuffer[(LocalDate, CinemaShowtimes)]): Unit = {
    val sorted = showtimes.sortInPlaceBy(_.dateTime)      // stable, as `sortBy` was
    var from = 0
    while from < sorted.length do {
      val date = sorted(from).dateTime.toLocalDate
      var to = from + 1
      while to < sorted.length && sorted(to).dateTime.toLocalDate == date do to += 1
      runs += date -> CinemaShowtimes(cinema, sorted.slice(from, to).toList)
      from = to
    }
  }

  /** Dates ascending, a date's cinemas by their earliest showtime that day, `displayName` breaking ties. */
  private def runBefore(x: (LocalDate, CinemaShowtimes), y: (LocalDate, CinemaShowtimes)): Boolean = {
    val byDate = x._1.compareTo(y._1)
    if byDate != 0 then byDate < 0
    else {
      val byFirst = firstOf(x._2).compareTo(firstOf(y._2))
      if byFirst != 0 then byFirst < 0 else x._2.cinema.displayName < y._2.cinema.displayName
    }
  }

  /** A run's first showtime; a run of none (they are built around one) sorts last. */
  private def firstOf(run: CinemaShowtimes): LocalDateTime = run.showtimes match {
    case first :: _ => first.dateTime
    case other      => other.headOption.fold(LocalDateTime.MAX)(_.dateTime)
  }

  /** Consecutive runs of one date gathered into that day's list. */
  private def byDay(runs: ArrayBuffer[(LocalDate, CinemaShowtimes)]): List[(LocalDate, Seq[CinemaShowtimes])] = {
    val days = List.newBuilder[(LocalDate, Seq[CinemaShowtimes])]
    var i = 0
    while i < runs.length do {
      val date = runs(i)._1
      val day  = List.newBuilder[CinemaShowtimes]
      while i < runs.length && runs(i)._1 == date do { day += runs(i)._2; i += 1 }
      days += date -> day.result()
    }
    days.result()
  }

  /** displayName → Cinema (cinemas are `Source`s, so reuse the shared map). */
  private def cinemaByName(name: String): Option[Cinema] =
    Source.byDisplayName.get(name).collect { case c: Cinema => c }
}
