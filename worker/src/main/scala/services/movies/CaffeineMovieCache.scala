package services.movies

import java.util.concurrent.ConcurrentHashMap

import models.{CacheKey, FilmId, LeanRecords, StoredMovieRecord, StringPool}
import models.{MovieRecord, Source, SourceData, ShowtimesDigest}
import play.api.Logging
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer
import tools.Stoppable

/**
 * Caffeine-backed `MovieCache` with write-through to `MovieRepository`.
 *
 * One resident corpus ([[ResidentCorpus]]): every stored film, never expiring in-process (films
 * change slowly; restarts re-warm via `rehydrate`).
 *
 * Pure reads (`get`, `snapshot`, `entries`) have no side
 * effects — callers that want to *trigger* a lookup on miss go through
 * `MovieService` (which owns the worker pool + dedup).
 *
 * What this class OWNS is the way into the resident corpus: the write funnels (`put`'s
 * key gate, `putIfPresent`, the identity projection's writes), the per-title locks and the
 * cache-or-store reads. The Caffeine map, its [[CorpusIndex]] and the store / evict funnels
 * are its [[ResidentCorpus]]'s; hydration and the change-stream mirror are its
 * [[CorpusMirror]]'s, which reaches the corpus only through those funnels.
 */
class CaffeineMovieCache(
  repository: MovieRepository & MovieChangeFeed,
  // Called after a merge whose inputs changed an enrichment's resolution, to
  // re-kick that enrichment as a worker task (per case). Default no-op for unit
  // tests + non-worker builds; the worker wires `QueueEnrichmentRetrigger`.
  retrigger: EnrichmentRetrigger = EnrichmentRetrigger.noop,
  // The country's title rules, wired from the worker's `country`. Every `CacheKey` this cache
  // builds — including the ones built on the change-stream driver thread and in
  // the rehydrate scheduler — keys through THIS instance, which is what makes
  // the cache's identity country-correct rather than process-global. REQUIRED,
  // not defaulted: this is the production cache, and every CacheKey it builds
  // is a row identity.
  override val normalizer: TitleNormalizer,
  // The silent-write-skip counter (`putIfPresent`) — see `ListingIntakeMetrics`. No-op for
  // web/tests; the worker wires `WorkerTaskMetrics`.
  listingIntakeMetrics: ListingIntakeMetrics = ListingIntakeMetrics.noop,
  // Stamps `lastModified`. System time in production; specs pin or step it.
  clock: java.time.Clock,
  // Where the cache interns the strings a slot repeats across cinemas. The worker hands every
  // country's cache the process's one pool (owned by `WorkerMetrics`, whose gauges read it); a
  // lone cache — tests included — gets its own.
  val stringPool: StringPool = new StringPool,
  // How the cache is kept in step with its store — the boot hydrate, the rehydrates and the
  // change-stream mirror ([[CorpusMirror]]). The worker's root builds it with its retry budget,
  // cadence, metrics and boot readers; specs and a lone cache take the defaults.
  mirror: CorpusMirror = CorpusMirror.standalone(tools.Sleep.Blocking)
) extends MovieCache with Stoppable with Logging {
  // The resident corpus — the Caffeine map, its index and the funnels that are the only ways into it ([[ResidentCorpus]]).
  private val resident = new ResidentCorpus(repository, normalizer, clock, stringPool)
  import resident.{announce, changed, evict, store, touch}
  private val corpusIndex   = resident.index
  private val residentShape = resident.shape

  // Writes deferred this process's lifetime because the store could not say whether a document
  // holds their key. Read by the specs: a non-zero value means scrapes are landing against an
  // unreadable corpus, which is the state that used to silently prune boards.
  private[services] val skippedUnreadable = new java.util.concurrent.atomic.AtomicLong(0)

  /** The permanent id behind `key`: the one the index holds, else the stored row's, else
   *  a fresh one for a row this cache is about to create. Ids are never re-derived from
   *  a key — see [[FilmId]]. */
  private def idFor(key: CacheKey)(using LatestTitleYear): Option[FilmId] =
    corpusIndex.idOf(key).orElse(repository.findByKeyChecked(key).fold(
      answered = row => Some(row.id),
      absent   = Some(FilmId.fresh(key, corpusIndex.holdsId)),
      // The store could not say whether a document holds this key. Minting an id
      // here would write a SECOND document for the key once the store recovers
      // (a failed read is not "absent") — the caller defers instead.
      failed   = None))

  private def deferUnreadableWrite(key: CacheKey): WriteOutcome = {
    logger.warn(s"Deferring write of '${key.cleanTitle}' (${key.year.getOrElse("—")}): the store could not say " +
      "whether a document already holds the key, and writing would risk a second one.")
    skippedUnreadable.incrementAndGet()
    WriteOutcome.Declined("key-unreadable")
  }

  private[services] def idOf(key: CacheKey): Option[FilmId] = corpusIndex.idOf(key)

  /** What the index currently believes, for `VenueSlotsEquivalenceSpec`: a venue apply must leave
   *  it exactly as a whole-film apply does. */
  private[services] def indexSnapshot: Map[CacheKey, FilmId] = corpusIndex.snapshot

  def onResident(listener: (CacheKey, Option[StoredMovieRecord]) => Unit): Unit = resident.onResident(listener)

  def occupancy: tools.CacheOccupancy = resident.occupancy
  def lastModified: java.time.Instant = resident.lastModified

  // Per-normalised-title locks for `recordCinemaScrape`. Two cinemas
  // first-scraping the same brand-new film concurrently used to each see an
  // empty cache in their redirect check and each created its own row at a
  // different `(title, year)` key. Serialising the redirect-then-put step
  // per normalised title eliminates that race; films with different
  // normalised titles still scrape in parallel.
  private val titleLocks = new ConcurrentHashMap[String, AnyRef]()
  private def lockFor(rawTitle: String): AnyRef =
    titleLocks.computeIfAbsent(normalizer.sanitize(rawTitle), _ => new Object())

  /** The lock that serialises every read-modify-write on rows whose
   *  normalised cleanTitle matches `cleanTitle`. Reentrant (JVM
   *  `synchronized`), so a body that itself calls `rekey` or
   *  `recordCinemaScrape` for the same title doesn't self-deadlock. */
  private[services] def withTitleLock[A](cleanTitle: String)(body: => A): A =
    lockFor(cleanTitle).synchronized(body)

  def onChanged(listener: FilmId => Unit): Unit = resident.onChanged(listener)

  // Hydrate from Mongo on construction, here — after the funnels and the index it fills, before
  // the HTTP request that could read the cache (see `CorpusMirror.Attached.bootHydrate`).
  private val mirrored = mirror.attach(resident, logger)
  mirrored.bootHydrate()(using LatestTitleYear.of(clock)) // the boot's one read of the year, held across its retries

  /** Set once a rehydrate's corpus read has been answered whole, and never cleared. */
  def hydrated: Boolean = mirrored.hydrated

  // Key by the title's OWN form — the same input the display vote
  // (`MovieRecord.displayTitle`) sanitizes — so a record's identity always
  // matches what it shows, and two listings are merged only when they resolve
  // to the same title key on their own. `CacheKey.normalized` still applies
  // `sanitize` (= `normalize` Arabic→Roman + `canonical` & → i / "Gwiezdne
  // Wojny:" + deburr), so the GLOBAL canonical folds stay in the key; only the
  // GlobalStructural decoration strip (anniversary / "- wersja X" / slash
  // suffix / Cykl prefix / restored) is left out — that tier now only feeds
  // `apiQuery` for external lookups, not identity.
  private[services] def keyOf(title: String, year: Option[Int]): CacheKey =
    CacheKey(title, year, normalizer)

  private[services] def get(key: CacheKey): Option[MovieRecord] = resident.held(key)

  /** Persist a row at `key`, under the film id the key already has (the index's, else the stored
   *  document's, else a fresh one). Deferred when the store cannot say whether a document holds
   *  the key, and refused when another film does (`persist`). Which listings are one film is the
   *  identity projection's to decide ([[writeProjected]]); this write folds nothing. */
  private[services] def put(key: CacheKey, e: MovieRecord)(using LatestTitleYear): WriteOutcome =
    idFor(key).fold(deferUnreadableWrite(key)) { id =>
      val outcome = persist(key, e, id)
      if (outcome == WriteOutcome.Written) changed(id)
      outcome
    }

  private def persist(key: CacheKey, e: MovieRecord, id: FilmId): WriteOutcome = corpusIndex.idOf(key).filter(_ != id) match {
    case Some(holder) =>
      // A DIFFERENT film already answers to this key: two films sharing a title and a
      // year. Writing would put a second document under one key and drop the holder out
      // of the cache — the property spec's first find. The row stays where it is instead.
      logger.warn(s"Refusing to write '${key.cleanTitle}' (${key.year.getOrElse("—")}) as $id: another film " +
        s"($holder) holds that key. The row keeps its current key.")
      WriteOutcome.Declined("key-held-by-another-film")
    case None => repository.writeFence.writing(id) {
      val clean  = ResidentRecords.withoutZeroRatings(e)
      val prior  = resident.held(key)
      val cached = residentShape.replacing(prior, clean)
      store(key, cached, id)
      // `clean` may carry stripped slots (folds/canonicalize read from the stripped cache);
      // `upsert` re-stitches those from the film's screenings so a full write never deletes them.
      val outcome = repository.upsert(id, key, clean)
      if (outcome.failed || outcome == WriteOutcome.IdentityHeld) {
        // …and a write that FAILED — or that `movies` DECLINED because another document holds
        // the key or tmdbId, which writes nothing just the same — leaves the cache as it was
        // before it. Kept, the unwritten row made every later identical scrape diff as a no-op
        // (`putIfPresent`'s write guard compares against it), so the write was never retried:
        // on 2026-09-24 a codec bug failed 34 upserts over ~6h and two new films never reached
        // the site until a restart. Rolled back, the next scrape finds the row as Mongo has it
        // — absent for a new film, so it `put`s again — and retries (a held identity is usually
        // a merge's losers, gone by then). Only if the entry is still the one written here: a
        // concurrent writer or an eviction may have replaced it since. A failure itself is
        // logged and counted by the repository.
        prior match {
          case Some(previous) => resident.restore(key, cached, previous, id)
          case None           => resident.unstore(key, cached)
        }
        announce(key)
      }
      touch()
      outcome
    }
  }

  private[services] def writeProjected(id: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome =
    corpusIndex.idOf(key).filter(_ != id) match {
      case Some(_) => WriteOutcome.IdentityHeld
      case None => repository.writeFence.writing(id) {
        val clean   = ResidentRecords.withoutZeroRatings(e)
        val outcome = repository.upsert(id, key, clean)
        if (outcome == WriteOutcome.Written) {
          corpusIndex.keyOf(id).filter(_ != key).foreach(evict)
          store(key, residentShape.replacing(resident.held(key), clean), id)
          touch()
        }
        outcome
      }
    }

  private[services] def holdsSlotsLean: Boolean = repository.hasScreenings && repository.hasSlots

  private[services] def patchProjected(id: FilmId, key: CacheKey, before: MovieRecord, after: MovieRecord,
                                       only: Option[Set[Source]]): WriteOutcome = {
    // Only over the production storage split: a store holding showtimes inline in the record compares slots
    // showtime-blind, so a patch would not see a slot whose showtimes alone moved. And never a film changing TMDB id:
    // that write's order against the other films' is the unique index's, which the whole write is ordered by.
    val patched = repository.hasScreenings && repository.hasSlots && before.tmdbId == after.tmdbId && withTitleLock(key.cleanTitle) {
      corpusIndex.idOf(key).contains(id) && repository.writeFence.writing(id) {
        // Resident as the projection read it: what the store holds, so the patch from it is the whole change.
        resident.held(key).exists(_ eq before) && {
          val clean = ResidentRecords.withoutZeroRatings(after)
          // Diffed only `only` when given: the sources that may differ, every other the same slot on both sides.
          repository.updateIfPresent(id, key, only.fold(before)(LeanRecords.only(before, _)), only.fold(clean)(LeanRecords.only(clean, _))) &&
            { store(key, residentShape.over(before, clean), id); touch(); true }
        }
      }
    }
    if (patched) WriteOutcome.Written else writeProjected(id, key, after)
  }

  private[services] def retireProjected(id: FilmId): WriteOutcome = {
    val outcome = repository.delete(id)
    if (outcome == WriteOutcome.Written) {
      corpusIndex.keyOf(id).foreach(evict)
      RemovalAudit.filmRemoved("identity.projection", id.value, reason = "retired-by-overlap")
      touch()
    }
    outcome
  }

  // An enrichment write (Filmweb slot, IMDb slot, …) at a stable key: the injected [[EnrichmentRetrigger]] decides
  // which enrichments its input-field deltas invalidated and re-kicks them as worker tasks.
  private[services] def retriggerAfterEnrichment(key: CacheKey, before: MovieRecord, after: MovieRecord)(using LatestTitleYear): Unit =
    retrigger.retriggerChanged(key, before, after)

  /** The film's currently-stored record for `key`: the live cache entry when
   *  resident, else a direct `movies` read. The TMDB resolve's carry-forward
   *  (`MovieService.runTmdbStageSync`) reads this rather than the Caffeine-only
   *  `get`, so a cold / evicted / re-keyed entry doesn't make the rebuild read
   *  EMPTY and null the scores the `*Ratings` refreshers own (and the cinema
   *  slots) — the "ratings keep disappearing" clobber. On a warm cache it's just
   *  `get`; the `movies` read only happens on a miss. */
  private[services] def storedChecked(key: CacheKey)(using LatestTitleYear): tools.ReadOutcome[MovieRecord] =
    get(key).fold(findStoredChecked(key).map(_.record))(tools.ReadOutcome.Answered(_))

  /** The stored row behind `key` — by id when the index knows it, by key otherwise. */
  private def findStoredChecked(key: CacheKey)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    corpusIndex.idOf(key).fold(repository.findByKeyChecked(key))(repository.findByIdChecked(_))

  /** Conditional write — applies `updater` to the row if it currently exists
   *  in the cache, otherwise a no-op. Returns true if the write landed.
   *
   *  Used by the rating refreshers (`ImdbRatings`, `SiteRatings`) so a rating fetch that
   *  finishes after a concurrent `cache.invalidate` doesn't resurrect the row.
   *  The updater runs inside Caffeine's per-key compute lock so two
   *  concurrent rating updates on the same key serialize cleanly. The Mongo
   *  side uses `replaceOne(upsert=false)` for the same no-resurrect
   *  guarantee against a concurrent `repository.delete`.
   *
   *  The updater takes the CURRENT value (the freshest cached row) rather
   *  than a captured snapshot — so a listener that read the row, made a
   *  slow network call, and now wants to update one field doesn't clobber
   *  concurrent updates to other fields. */
  private[services] def putIfPresent(key: CacheKey, updater: MovieRecord => MovieRecord): Boolean =
    updateResident[MovieRecord](key) { current =>
      val u = updater(current)
      // An updater that hands the row back untouched changed nothing: keep the resident
      // value as it is, rather than stripping, re-indexing and diffing every slot of it
      // to find that out. The landing's duplicate-slot drop does this once per listing,
      // on a row that can carry thousands of venues. A zero rating still takes the long
      // way, because `withoutZeroRatings` would change it.
      // Cache stores the STRIPPED record; the write uses the FULL one so the
      // screenings-diff has real showtimes.
      Option.unless((u eq current) && !ResidentRecords.carriesZeroRating(current)) {
        val full = ResidentRecords.withoutZeroRatings(u)
        (residentShape.over(current, full), full)
      }
    } { (id, prior, updated, fullAfter) =>
      // Write-guard by DIGEST: equal non-showtime fields AND equal per-slot showtime digest
      // ⇒ no real change, skip the write. See ShowtimesDigest.leanEqual.
      // Equal is the common case — an unchanged re-scrape re-asserting its slot — and it
      // skips the repository entirely: each no-op write would be an `updatedAt`-only
      // `updateOne`, an oplog entry and a change-stream `updateLookup` per row, per pass,
      // the dominant load on the shared-CPU Mongo.
      // Guard and write narrowed to the slots the updater handed back as other objects than the resident row's, as
      // `putSlotsIfPresent` narrows them: every comparison and diff is per source, and a slot it hands back as held
      // differs in none. A rating write of a US wide release compared and diffed all of its 3,000+ slots.
      val moved = ResidentRecords.movedSources(prior, fullAfter)
      LeanRecords.equalAt(fullAfter, prior, moved) ||
        writeThrough(key, id, prior, updated, LeanRecords.only(prior, moved), LeanRecords.only(fullAfter, moved))
    }

  /** The read-modify-write both [[putIfPresent]] and [[putSlotsIfPresent]] make of a resident row.
   *
   *  Serialised under the per-title lock that `recordCinemaScrape` and `rekey` also hold.
   *  Caffeine's `computeIfPresent` is atomic for a single KEY, but a rating update racing a
   *  concurrent `rekey` (which invalidates the old key and re-puts under a new one) could land on a
   *  key being torn out from under it — the write silently lost. Sharing the title lock (reentrant;
   *  always acquired before Caffeine's compute lock, so the order stays title→Caffeine and can't
   *  deadlock) makes every read-modify-write on a row — scrape, rekey, rating — mutually exclusive.
   *  The slow rating HTTP fetch already happened in the caller; only the cache write is held here.
   *
   *  `compute` runs inside Caffeine's compute lock on the resident row: the row to keep resident and
   *  what the write needs (`W`), or None to keep the row as it is. Both `before` and its result are
   *  captured there so the pair is atomic: the repository write uses the pair to compute a per-field
   *  diff — out-of-band Mongo edits to fields the updater didn't touch (e.g. `FilmwebUrlAudit`
   *  clearing `filmwebUrl` while we're bumping `filmwebRating`) survive the write. `persist` writes
   *  a row that changed, under the id the index holds for its key — `computeIfPresent` writes inside
   *  Caffeine's own lock, so it cannot go through `store`, and need not. */
  private def updateResident[W](key: CacheKey)(compute: MovieRecord => Option[(MovieRecord, W)])(
      persist: (FilmId, MovieRecord, MovieRecord, W) => Boolean): Boolean =
    withTitleLock(key.cleanTitle) { fencingResident(key) {
      val before = new java.util.concurrent.atomic.AtomicReference[MovieRecord]()
      val work   = new java.util.concurrent.atomic.AtomicReference[W]()
      val updated = computeResident(key) { current =>
        before.set(current)
        compute(current).fold(current) { case (next, w) => work.set(w); next }
      }
      updated.fold(false) { updated =>
        val prior = before.get()
        (updated eq prior) || persist(resident.residentIdOf(key), prior, updated, work.get())
      }
    } }

  /**
   * [[putIfPresent]] of an update to some of a row's slots — each of `sources` set to `slotOf` what it held — in work
   * independent of how many OTHER slots the row carries: a venue page landing on the slots that name it (the detail
   * handler), or one listing's slot.
   *
   * THE BUG THIS REPLACES. The landing wrote through `putIfPresent`, which re-indexes the
   * whole row, strips every slot and compares every slot: O(slots) per landing. A film
   * shown at N venues lands N times a tick, so that was O(N²) per film per tick — a re-scrape
   * of the US corpus took ~12x its first scrape, and prod paid it on every landing of a
   * widely shown film. The detail handler paid the same on every page read — 40% of a US
   * detail drain's CPU, its other claimants queued behind the title lock (JFR, 2026-10-07). Here the no-op guard
   * compares only the slots the write touches, the cache strips those alone, and the repository is handed the two
   * records narrowed to them — every diff the repository makes is per source, so the narrowed pair yields exactly the
   * patch the whole pair did.
   *
   * Identical results to `putIfPresent` by construction — the store, the cache and the films announced changed: the
   * other slots and every top-level field are the resident row's own on both sides of the diff. A row carrying a zero
   * rating, or a source that is not a cinema slot, takes `putIfPresent` itself — those are the writes that change more
   * than the slots.
   */
  private[services] override def putSlotsIfPresent(key: CacheKey, sources: Seq[Source])(slotOf: (Source, Option[SourceData]) => SourceData): Boolean =
    if (sources.exists(Source.cinemaOf(_).isEmpty) || get(key).exists(ResidentRecords.carriesZeroRating))
      putIfPresent(key, current => current.copy(data = sources.foldLeft(current.data)((data, source) => data + (source -> slotOf(source, data.get(source))))))
    else updateResident[Map[Source, SourceData]](key) { current =>
      // The write guard, asked of each slot written: `leanEqual` of the whole pair is exactly
      // this, since nothing else differs between them.
      val written = sources.distinct.flatMap { source =>
        val held = current.data.get(source)
        val slot = slotOf(source, held)
        Option.unless(held.exists(ShowtimesDigest.slotLeanEqual(_, slot)))(source -> slot)
      }.toMap
      Option.when(written.nonEmpty)((current.copy(data = current.data ++ written.view.mapValues(residentShape.slot)), written))
    } { (id, prior, updated, written) =>
      def only(data: Map[Source, SourceData]) = prior.copy(data = data)
      writeThrough(key, id, prior, updated, only(prior.data.view.filterKeys(written.contains).toMap), only(written))
    }

  /** Run a local write of the row RESIDENT at `key` inside the repository's write fence, so a
   *  change-stream read taken before it cannot roll it back (see [[FilmWriteFence]]). A key
   *  with no resident row has nothing a read could roll back — and nothing to write. */
  private def fencingResident[A](key: CacheKey)(write: => A): A =
    corpusIndex.idOf(key).fold(write)(repository.writeFence.writing(_)(write))

  /** Caffeine's `computeIfPresent` on `key`: the value `f` produced, or `None` — metered —
   *  when the key had left the cache by the time it computed. */
  private def computeResident(key: CacheKey)(f: MovieRecord => MovieRecord): Option[MovieRecord] =
    resident.compute(key)(f).orElse {
      // The Caffeine-level race the since-deleted `ScrapeLanding`'s comment on `landed` named: a
      // concurrent `rekey` of some OTHER title invalidated this key between the
      // read and this compute. Recorded here, not at each caller, because this is
      // the one place that KNOWS it happened — every `putIfPresent` caller
      // (scrape, rating refresh, rekey) shares the same race.
      listingIntakeMetrics.recordWriteSkipped(ListingIntakeMetrics.SkipReason.CacheMissRace)
      None
    }

  /** The repository half of [[putIfPresent]] / [[putSlotsIfPresent]]: write the `before` →
   *  `after` diff and announce the film changed, or on failure put the resident `prior` back in
   *  place of `updated`. */
  private def writeThrough(key: CacheKey, id: FilmId, prior: MovieRecord, updated: MovieRecord,
                           before: MovieRecord, after: MovieRecord): Boolean = {
    // ITS RESULT, not `true` — fixed 2026-09-13. This discarded
    // `repository.updateIfPresent`'s answer and reported success unconditionally,
    // so a genuine persistence failure (the Mongo document didn't match, or the
    // write threw and was caught into `false`) was invisible at every caller:
    // the index update already made the CACHE look correct, the since-deleted `ScrapeLanding`'s
    // `landed` gate — which existed precisely "to read the write", per its own
    // comment — saw `true` regardless, and the title was never spared from that
    // tick's prune nor counted anywhere. A row this happens to can look perfectly
    // healthy in-memory while Mongo silently never catches up.
    val wrote = repository.updateIfPresent(id, key, before, after)
    if (!wrote) {
      logger.warn(s"MovieCache.putIfPresent(${key.cleanTitle}, ${key.year.getOrElse("—")}): " +
        "the repository write reported failure for a row the cache still holds resident " +
        "— the Mongo document didn't match, or the write itself failed.")
      listingIntakeMetrics.recordWriteSkipped(ListingIntakeMetrics.SkipReason.RepositoryWriteFailed)
      // …and put the resident row BACK. The write guard diffs against it, so a
      // cache left holding the state Mongo never took would make the next identical
      // update (the next tick re-asserting the same slot) look like a no-op: skipped,
      // reported as success, the failure healed in memory and never in Mongo. `replace`
      // only if it is still ours — under the title lock nothing else wrote this key,
      // but an eviction may have.
      if (resident.restore(key, updated, prior, id)) announce(key)
    }
    touch()
    if (wrote) changed(id)
    wrote
  }

  /** Drop a row from the resident corpus + Mongo — used by the TMDB stage to clear
   *  a stale row before re-keying it under a corrected (title, year). */
  private[services] def invalidate(key: CacheKey)(using LatestTitleYear): Unit = {
    val id = corpusIndex.idOf(key)
    evict(key)
    id.orElse(repository.findByKeyChecked(key).answered.map(_.id)).foreach(repository.delete)
    touch()
  }

  private[services] override def invalidateIf(key: CacheKey)(gone: MovieRecord => Boolean)(using LatestTitleYear): Boolean =
    withTitleLock(key.cleanTitle) {
      get(key).forall(gone) && {
        val deleted = corpusIndex.idOf(key).orElse(repository.findByKeyChecked(key).answered.map(_.id))
          .forall(repository.delete(_) == WriteOutcome.Written)
        if (deleted) { evict(key); touch() }
        deleted
      }
    }

  def snapshot(): Seq[StoredMovieRecord] = resident.snapshot()

  /** Snapshot of (key, enrichment) pairs for the IMDb refresh loop. */
  private[services] def entries: Seq[(CacheKey, MovieRecord)] = resident.entries

  /** Put every stored row and evict the keys gone from the store; how many rows it put (see
   *  [[CorpusMirror]]). An incomplete read changes nothing. */
  def rehydrate(): Int = mirrored.rehydrate()

  /** Test seam: how this cache is kept in step with its store -- the change stream's upsert, venue-slots and delete
   *  applies and the cold-retry tick a spec drives by hand ([[CorpusMirror]]). */
  private[services] def mirroring: CorpusMirror#Attached = mirrored

  def start(): Unit = mirrored.start()
  def stop(): Unit = mirrored.stop()
}

