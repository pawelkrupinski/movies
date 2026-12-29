package services.readmodel

import tools.LibraryEquality.given

import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*

import models.{CardId, City, CityScreening, CitySlug, Country, ResolvedMovie, ScreeningId}
import play.api.Logging
import tools.TickRun

/**
 * The serving app's warm view of the denormalised read model. Holds the two
 * derived collections in memory — resolved movies by id, and screenings indexed
 * by city — and applies the `web_movies` / `web_screenings` change events
 * (inserts/updates AND deletes, both of which those streams deliver) that
 * [[ReadModelStreams]] delivers to it, with [[ReadModelUpkeep]]'s periodic
 * drift-checked reload as the backstop (a full reload only when a stream has died
 * or a server-side count drifts — see `ReadModelUpkeep.backstopTick`).
 * The web never touches the `movies` collection or a MovieRecord.
 *
 * `lastModified` bumps on every applied change, so it's a *tight* cache-version
 * signal: it advances only when a resolved movie or a screening actually
 * changes — a no-op scrape tick on the worker moves nothing here.
 *
 * The join is ordering-tolerant: a screening whose movie document hasn't landed yet
 * is simply skipped by `MovieControllerService` until it does, so the
 * movie-before-screenings write order is preferred but not required.
 */
open class WebReadModel(
    reader: ReadModelReader,
    // What the change stamps are read from; the system clock outside specs.
    clock:             java.time.Clock,
    // The country this deployment serves. Every country owns its own city slugs, so a
    // slug means a city only within one: `aberdeen` is the UK's Aberdeen and South
    // Dakota's. The model serves a row under a slug only when its venue is this country's
    // (or retired, so on no country's page), and reads the slugs THIS country's cities
    // used to answer at (`Country.formerSlugs`) alongside their own. `None` — specs over
    // one country's fixture rows — takes every row and no former slugs.
    servingCountry:    Option[Country] = None,
    // When the model was opened: its change stamps start here ([[WebReadModel.opened]] reads it off `clock`, once).
    openedAt:          java.time.Instant) extends Logging {

  private val formerSlugs: CitySlug => Seq[CitySlug] = servingCountry.fold((_: CitySlug) => Seq.empty[CitySlug])(c => c.formerSlugs)

  /** Is `cinema` a venue some OTHER country lists? Such a row is never this
   *  deployment's to serve, whatever slug it was filed under. */
  private def foreign(cinema: String): Boolean =
    servingCountry.exists(country => City.forCinemaNamed(cinema).exists(_.country != country))

  private val movies = new ConcurrentHashMap[CardId, ResolvedMovie]()
  // citySlug -> (screeningId -> CityScreening). The per-city bucket is the
  // per-request read key (`/:city/api/repertoire`), so it's pre-indexed rather
  // than scanned on every request.
  private val byCity = new ConcurrentHashMap[CitySlug, ConcurrentHashMap[ScreeningId, CityScreening]]()

  // The change stamps: model-wide, and each city's conditional-GET validator.
  private val stamps = new ReadModelStamps(clock, formerSlugs, openedAt)

  /** Model-wide change stamp — see [[ReadModelStamps.lastModified]]. */
  def lastModified: java.time.Instant = stamps.lastModified

  /** The conditional-GET validator for one city — see [[ReadModelStamps.lastModifiedFor]]. */
  def lastModifiedFor(citySlug: CitySlug): java.time.Instant = stamps.lastModifiedFor(citySlug)

  private val filmCities = new FilmCities

  /** The projection `FilmSlugs` is a pure function of ([[FilmSlugs.addressedBy]]). Two movie
   *  documents with equal keys assign identical addresses, so a change between them is
   *  city-scopable; a change to one is not. */
  private def slugKey(m: ResolvedMovie) = FilmSlugs.addressedBy(m)

  /** True when the two documents are equal everywhere except `synopsisByCity` —
   *  the one field whose effect is confined to named cities. */
  private def differsOnlyInSynopsisByCity(previous: ResolvedMovie, current: ResolvedMovie): Boolean =
    previous.copy(synopsisByCity = current.synopsisByCity) == current

  /** The city slugs whose rendered synopsis moved: an entry added, removed or
   *  rewritten. A removal counts — that city falls back to `synopsis` and its
   *  bytes change with it. */
  private def citiesWithChangedSynopsis(previous: ResolvedMovie, current: ResolvedMovie): Seq[CitySlug] =
    (previous.synopsisByCity.keySet ++ current.synopsisByCity.keySet)
      .filter(slug => previous.synopsisByCity.get(slug) != current.synopsisByCity.get(slug))
      .toSeq.map(CitySlug(_))

  private def citiesScreening(filmId: CardId): Seq[CitySlug] = filmCities.of(filmId)

  // ── Read surface (controllers) ──────────────────────────────────────────────

  def movie(id: CardId): Option[ResolvedMovie] = Option(movies.get(id))
  def allMovies(): Seq[ResolvedMovie]           = movies.values.asScala.toSeq

  /** An index that is a pure function of the films' [[slugKey]]s,
   *  rebuilt only when that corpus changes: it walks every movie, and a request
   *  would otherwise redo that work every time.
   *
   *  VERSIONED BY THE FILM CORPUS, NOT BY EVERY CHANGE. The stamps' floor moves
   *  only when a film enters, leaves, or changes its [[slugKey]] — the only things
   *  that can re-address anything. Keyed on the model-wide stamp instead, a
   *  showtime edit anywhere discarded the map and the next render rebuilt every
   *  address in the corpus; screenings are the bulk of all events, so the memo
   *  almost never hit. */
  private final class CorpusIndex[A](build: Seq[ResolvedMovie] => A) {
    private val cached = new java.util.concurrent.atomic.AtomicReference[Option[(java.time.Instant, A)]](None)
    def current: A = {
      val stamp = stamps.floor
      cached.get.collect { case (`stamp`, held) => held }.getOrElse {
        val fresh = build(allMovies())
        cached.set(Some((stamp, fresh)))
        fresh
      }
    }
  }

  // The clean-title strip is the serving country's; a model with no country (specs) uses the default's.
  private val filmSlugsIndex  = new CorpusIndex(FilmSlugs.forCountry(servingCountry.getOrElse(Country.default)))
  private val filmTitlesIndex = new CorpusIndex(FilmTitles(_))

  /** Film→URL addressing for the whole corpus at once ([[FilmSlugs]] explains
   *  why it can't be a per-title fold). */
  def filmSlugs: FilmSlugs = filmSlugsIndex.current

  /** Title→film for the legacy `?title=` address ([[FilmTitles]] explains why
   *  it is a fold, not a string match). */
  def filmTitles: FilmTitles = filmTitlesIndex.current
  def screeningsForCity(citySlug: CitySlug): Seq[CityScreening] = cityRows(citySlug, _ => true)

  /** [[screeningsForCity]] narrowed to the films `filmIds` names: the same rows, found
   *  without first copying the city's whole bucket. A film page asks this of every city
   *  of its country (`citiesShowing`), and copying each city's rows to find one film's
   *  was most of what the page allocated. Exact, because the former-slug fill below
   *  only ever compares rows of the same film. */
  def screeningsOfFilms(citySlug: CitySlug, filmIds: Set[CardId]): Seq[CityScreening] =
    cityRows(citySlug, row => filmIds(row.filmId))

  private def cityRows(citySlug: CitySlug, keep: CityScreening => Boolean): Seq[CityScreening] = {
    val current = bucket(citySlug, keep)
    // A city that changed slug still has most of its rows projected under the
    // OLD one (see `Country.formerSlugs`), and would otherwise serve almost nothing
    // until every one of its films had been projected again. Rows under the
    // current slug WIN — they are the freshly projected ones — and the former
    // bucket only fills the venues that have not caught up yet. (A row of a venue
    // the roster knows is filed under that venue's page already — `onCurrentPage`
    // — so what a former bucket holds is the rows of venues it does not.)
    val former = formerSlugs(citySlug).flatMap(bucket(_, keep))
    if former.isEmpty then current
    else {
      val projected = current.map(s => (s.filmId, s.cinema)).toSet
      current ++ former.filter(s => !projected((s.filmId, s.cinema)))
    }
  }

  private def bucket(citySlug: CitySlug, keep: CityScreening => Boolean): Seq[CityScreening] =
    Option(byCity.get(citySlug)).map(_.values.asScala.iterator.filter(s => keep(s) && !foreign(s.cinema)).toSeq)
      .getOrElse(Seq.empty)
  /** Every cached screening across all cities — the read cache's full
   *  `web_screenings` view, used by the dev `/debug/readmodel` dump. */
  def allScreenings(): Seq[CityScreening] =
    byCity.values.asScala.flatMap(_.values.asScala).toSeq

  // ── Change-stream appliers ──────────────────────────────────────────────────

  private[readmodel] def applyMovieUpsert(m: ResolvedMovie): Unit = {
    streamedDuringReload.get.foreach(_.movies.add(m._id))
    val previous = Option(movies.put(m._id, m))
    // A REWRITE THAT CHANGED NOTHING INVALIDATES NOTHING. The stream carries
    // document WRITES, not content changes: a re-key or a venue re-projection
    // rewrites rows wholesale (`replaceFilm` once rewrote all 298 rows for one
    // venue) and every one of them arrives here as an upsert. Bumping on the
    // write threw away the city's page, its gzipped body and every client's 304
    // for bytes identical to those already held. These are pure case classes
    // with no timestamp, so structural equality is exactly the question "would
    // any client see different bytes?".
    upsertTouches(previous, m).fold(stamps.touchEveryCity())(_.foreach(stamps.touchCity))
  }

  /** The cities whose pages `m`'s upsert over `previous` changes: none when nothing changed, every city (None) when a
   *  film ENTERS the corpus or changes its slug key -- that reshuffles addresses corpus-wide (see
   *  [[ReadModelStamps]]'s floor). A blurb that landed for ONE city is one city's change. `synopsisFor` reads that
   *  city's `synopsisByCity` entry and falls back to the city-independent `synopsis` only when it has none, so when
   *  the document differs in NOTHING ELSE, exactly the cities whose entry moved render different bytes -- including
   *  one whose entry was removed, which now falls back. Everything else (a rating, a poster, the fallback synopsis)
   *  reaches every city screening the film. */
  private def upsertTouches(previous: Option[ResolvedMovie], m: ResolvedMovie): Option[Seq[CitySlug]] =
    if previous.contains(m) then Some(Nil)
    else previous.filter(slugKey(_) == slugKey(m)).map { p =>
      if differsOnlyInSynopsisByCity(p, m) then citiesWithChangedSynopsis(p, m) else citiesScreening(m._id)
    }

  private[readmodel] def applyMovieDelete(id: CardId): Unit = {
    // Only a film we actually held frees a slug for a namesake in another city.
    // Deletes on this collection are mostly RE-KEYS, so one naming an id this
    // model never saw is ordinary traffic — and it re-addresses nothing.
    streamedDuringReload.get.foreach(_.movies.add(id))
    if Option(movies.remove(id)).isDefined then stamps.touchEveryCity()
  }

  /** The row filed under the page its cinema is listed on NOW, rather than the
   *  slug it was projected under. Which page lists which venue is roster data
   *  (Poland's is re-clustered by `data/pl/scripts/build_pages.py`), and a row is
   *  only re-projected when its film is — up to a whole scrape cadence later. Re-
   *  addressed here, a venue that moved pages is served from its new page the
   *  moment this tier starts, and never again from the one it left. A venue the
   *  roster no longer knows keeps the slug it was projected under. */
  private def onCurrentPage(s: CityScreening): CityScreening = {
    val paged = City.forCinemaNamed(s.cinema).map(_.slug) match {
      case Some(page) if page != s.city => s.copy(city = page)
      case _                            => s
    }
    // Every row enters through here (boot load, backstop reload, change stream), so this
    // is where its showtimes join the shared instants and URL prefixes — see `ShowtimePool`.
    shared.share(paged)
  }

  private val shared = new models.ShowtimePool

  private[readmodel] def applyScreeningUpsert(projected: CityScreening): Unit = {
    val s        = onCurrentPage(projected)
    streamedDuringReload.get.foreach(_.rows.add(s._id))
    streamedDuringReload.get.foreach(_.placements.add((s.filmId, s.city)))
    val bucket   = byCity.computeIfAbsent(s.city, _ => new ConcurrentHashMap[ScreeningId, CityScreening]())
    val previous = bucket.put(s._id, s)
    filmCities.add(s.filmId, s.city)
    // Only a row that actually differs changes what the city renders — see the
    // note on `applyMovieUpsert`. `previous` is null for a genuinely new row,
    // which is never equal to `s`, so a first insert still bumps.
    if previous != s then stamps.touchCity(s.city)
  }
  private[readmodel] def applyScreeningDelete(id: ScreeningId): Unit = {
    // The delete event carries only the id; it's globally unique, so drop it
    // from whichever city bucket holds it -- and bump only the cities that
    // actually held it.
    streamedDuringReload.get.foreach(_.rows.add(id))
    stamps.touchRemoved(evictFromBuckets(id))
  }

  /** Drop `id` from whichever city buckets hold it: the cities that did. */
  private def evictFromBuckets(id: ScreeningId): Seq[CitySlug] =
    byCity.asScala.collect { case (city, bucket) if Option(bucket.remove(id)).isDefined => city }.toSeq

  /** Full reload from the derived collections — boot hydrate, periodic backstop,
   *  and the `/rehydrate` endpoint. Additive-then-evict so a page render mid-
   *  reload never sees an empty corpus (mirrors `MovieCache.rehydrate`). A read
   *  that comes back INCOMPLETE adds what it reached and evicts nothing: an
   *  incomplete keyset scan holds only the pages before the failure, and evicting
   *  against it would drop every row after them from a model serving them
   *  correctly. Returns the movie-document count.
   *
   *  ONE CORPUS ON THE HEAP, NOT TWO. The screenings are STREAMED a page at a time
   *  and written over the live rows, never buffered whole: web-us heap-OOMed on
   *  2026-10-02 34s into a drift reload, its dump holding 196k `CityScreening`s
   *  for a 101k corpus — the buffered read and its `groupBy` beside the live
   *  buckets, ~400 MB each, in a 1 GiB heap. What the stream keeps per row is its
   *  id, which the row already holds. */
  def reload(): Int = {
    reloads.acquireUninterruptibly()
    try {
      val during = new WebReadModel.Streamed
      streamedDuringReload.set(Some(during))
      try reloadAround(during) finally streamedDuringReload.set(None)
    } finally reloads.release()
  }

  // Reloads take turns, on a one-permit semaphore (no monitor over the corpus read): the slot below is ONE, so a second reload running beside the first (the
  // /rehydrate button during a backstop reload) took it over, the first to finish cleared it, and
  // the other then evicted what a stream applied after its read.
  private val reloads = new java.util.concurrent.Semaphore(1)

  // What the change streams applied while a reload runs: newer than the reload's read, so the reload
  // neither overwrites nor evicts it. Each applier records it BEFORE it writes, and the reload
  // decides on each atomically with its own write of it.
  private val streamedDuringReload = new java.util.concurrent.atomic.AtomicReference[Option[WebReadModel.Streamed]](None)

  /** One reload: the movie documents read and written over the live ones, then the screenings streamed over them, then
   *  the verdict on what was read. Returns the movie-document count. */
  private def reloadAround(during: WebReadModel.Streamed): Int = {
    val moviesRead         = reader.findAllMoviesChecked().answered
    val moviesComplete     = applyMovies(moviesRead, during)
    val screeningsComplete = reloadScreenings(during)
    recordReload(moviesComplete, screeningsComplete)
    stamps.coverEveryCity()
    moviesRead.fold(0)(_.size)
  }

  /** What a reload's two reads were, for the model: whether the latest was complete, and whether it now serves a complete corpus. */
  private def recordReload(moviesComplete: Boolean, screeningsComplete: Boolean): Unit = {
    val complete = moviesComplete && screeningsComplete
    _lastReloadComplete.set(complete)
    if complete then _hydrated.set(true)
    else
      logger.warn(s"WebReadModel reload: incomplete read (movies complete=$moviesComplete, " +
        s"screenings complete=$screeningsComplete) — added what was read, evicted nothing it could not see.")
  }

  /** Write every movie document `moviesRead` holds over the live ones — but none the streams applied meanwhile —
   *  and, on a complete read, evict the ones it no longer holds: whether that read was complete. */
  private def applyMovies(moviesRead: Option[Seq[ResolvedMovie]], during: WebReadModel.Streamed): Boolean = {
    val applied = during.movies
    val ms      = moviesRead.getOrElse(Seq.empty)
    ms.foreach(m => movies.compute(m._id, (id, held) => if applied.contains(id) then held else m))
    moviesRead.foreach { _ =>
      val liveMovieIds = ms.iterator.map(_._id).toSet
      movies.keySet().removeIf(id => !liveMovieIds(id) && !applied.contains(id))
    }
    moviesRead.isDefined
  }

  /** Stream every served screening over the live rows — but none the streams applied meanwhile —
   *  and, on a complete read, evict the ones it did not see: whether that read was complete. */
  private def reloadScreenings(during: WebReadModel.Streamed): Boolean = {
    val sweep = new ScreeningSweep(during)
    val scan  = reader.foreachServedScreening(sweep.accept)
    sweep.conclude(scan)
    scan.isComplete
  }

  /** One streamed screenings read: each row written over the live ones as it arrives (none a stream applied meanwhile),
   *  what it saw kept per city, and, once the scan is over, the rows it did not see evicted if it was complete. */
  private final class ScreeningSweep(during: WebReadModel.Streamed) {
    private val applied        = during.rows
    private val seenByCity     = new java.util.HashMap[CitySlug, java.util.HashSet[ScreeningId]]()
    private val nextFilmCities = new java.util.HashMap[CardId, java.util.Set[CitySlug]]()

    def accept(projected: CityScreening): Unit = {
      val s = onCurrentPage(projected)
      byCity.computeIfAbsent(s.city, _ => new ConcurrentHashMap[ScreeningId, CityScreening]())
        .compute(s._id, (id, held) => if applied.contains(id) then held else s)
      seenByCity.computeIfAbsent(s.city, _ => new java.util.HashSet[ScreeningId]()).add(s._id)
      val _ = nextFilmCities.computeIfAbsent(s.filmId, _ => new java.util.HashSet[CitySlug]()).add(s.city)
    }

    def conclude(scan: tools.ScanOutcome): Unit =
      if scan.isComplete then {
        // A bucket left empty stays: removing it would race a stream apply already holding it.
        byCity.forEach { (city, bucket) =>
          val seen = Option(seenByCity.get(city)).getOrElse(java.util.Collections.emptySet[ScreeningId]())
          val _ = bucket.keySet().removeIf(id => !seen.contains(id) && !applied.contains(id))
        }
        // The incrementally-grown superset made exact again — with the rows the streams applied
        // meanwhile, which the scan may not have read.
        filmCities.rebuild(nextFilmCities, (filmId, city) => during.placements.contains((filmId, city)))
      } else filmCities.addAll(nextFilmCities)
  }

  // Whether the latest reload read both collections whole. Read by the tick thread right after its
  // own reload.
  private val _lastReloadComplete = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** Whether the latest [[reload]] read both collections whole. */
  private[readmodel] def lastReloadComplete: Boolean = _lastReloadComplete.get

  // Set once a reload has read BOTH collections whole, and never cleared: from then on the model
  // serves a complete corpus, and a later failed read only leaves it a little stale.
  private val _hydrated = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** Whether a read of both derived collections has ever completed — the web pod's readiness. Until
   *  it has, the model serves a corpus with holes (every city empty, or every film without
   *  showtimes), and a rolling deploy must not swap a warm pod for it. A genuinely empty corpus
   *  read whole counts: nothing is missing from it. */
  def hydrated: Boolean = _hydrated.get

  private[readmodel] def liveScreeningCount: Int = byCity.values.asScala.iterator.map(_.size).sum

  /** A read made because no complete one has been yet: the boot hydrate's failed. */
  private[readmodel] def coldReload(): TickRun = {
    logger.warn(s"WebReadModel cold-retry: no complete read yet (serving ${movies.size} movie(s), " +
      s"$liveScreeningCount screening(s)) — the boot hydrate read failed; reloading.")
    reloaded()
  }

  /** [[reload]], as a tick's run: [[TickRun.Incomplete]] when the read could not complete (logged by the reload). */
  private[readmodel] def reloaded(): TickRun = { val _ = reload(); TickRun.completedWhen(lastReloadComplete) }

  /** The mismatch between the server-side counts and the model, described, or `None` when they
   *  agree. A count that could not be taken is a mismatch: it is no evidence the model is right. */
  private[readmodel] def drift(): Option[String] = {
    val dbMovies     = reader.countMovies().answered
    val dbScreenings = reader.countScreenings().answered
    val drifted      = !dbMovies.contains(movies.size.toLong) || !dbScreenings.contains(liveScreeningCount.toLong)
    def shown(count: Option[Long]) = count.fold("unavailable")(_.toString)
    Option.when(drifted)(s"movies mem=${movies.size}/db=${shown(dbMovies)}, screenings mem=$liveScreeningCount/db=${shown(dbScreenings)}")
  }
}

object WebReadModel {
  /** A model opened now: its change stamps start at `clock`'s instant, read here once rather than by the constructor
   *  (CLAUDE.md, "No IO at construction"). */
  def opened(reader: ReadModelReader, clock: java.time.Clock, servingCountry: Option[Country] = None): WebReadModel =
    new WebReadModel(reader, clock, servingCountry, clock.instant())

  /** What the change streams applied during one reload: the movie documents' and the screening rows' ids, and each
   *  screening's (card, city) placement. */
  private final class Streamed {
    val movies: java.util.Set[CardId]                 = ConcurrentHashMap.newKeySet[CardId]()
    val rows: java.util.Set[ScreeningId]              = ConcurrentHashMap.newKeySet[ScreeningId]()
    val placements: java.util.Set[(CardId, CitySlug)] = ConcurrentHashMap.newKeySet[(CardId, CitySlug)]()
  }
}
