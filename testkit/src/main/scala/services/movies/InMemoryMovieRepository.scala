package services.movies

import scala.collection.mutable

import models.{CacheKey, FilmId, StoredMovieRecord}
import models.{MovieRecord, Source, SourceData}
import services.evidence.LatestTitleYear
import tools.ChangeStreamLiveness

/**
 * In-memory `MovieRepository` for tests — full write-through semantics without
 * needing a real Mongo cluster. Implements the `MovieRepository` trait so it slots
 * in wherever the production cache expects a repository.
 *
 * Stored by `FilmId` and looked up by the same normalized key formula as the
 * production repository (`normalizer.sanitize(title)|year`), so case + diacritic +
 * whitespace variants of the same title find one row exactly as they do in Mongo.
 *
 * Every upsert / delete is recorded in `upserts` / `deletes` in order so a
 * test can assert write-through behavior. Tests that don't care simply
 * ignore the buffers.
 */
class InMemoryMovieRepository(
  seed: Seq[(String, Option[Int], MovieRecord)] = Seq.empty,
  // Wire this to model the PRODUCTION storage split: showtimes stored in their own
  // collection keyed by film id, not inline in the record.
  //
  // Without it this fake cannot express the bug class that cost the most in 2026-07:
  // a merge or re-key is a RENAME, and the film's showtimes live under the OLD id, so
  // anything that writes the winner and deletes the loser destroys them. With showtimes
  // inline (the default) a fold unions the records and carries them for free, so every
  // merge/re-key spec passed while prod bled. Every routing decision below goes through
  // the SAME pure helpers `MongoMovieRepository` uses — `stripShowtimes`, `showtimesOf`,
  // `reStitch`, `stitch` — so the fake cannot drift from the real one.
  screenings: Option[ScreeningsRepository] = None,
  // The second half of the same split: the per-cinema `SourceData` themselves, out of
  // `movies.sourceData` and into `movie_slots`. Wire BOTH to get production's storage
  // shape — with only `screenings` the record still carries its cinema keys inline, so a
  // reader that never consults `movie_slots` still sees every cinema and the mid-migration
  // union (`SlotsRepository.merge`) is never exercised.
  slots: Option[SlotsRepository] = None,
  // The country whose rules derive a row's `_id`, mirroring `MongoMovieRepository`.
  // Required, and passed by name: a single-country spec hands it
  // `SingleCountryNormalizer.titleNormalizer`, a spec ABOUT country scoping its own instance.
  override val normalizer: services.titles.TitleNormalizer,
  // Stamps a write's `updatedAt` and a delivery's instant, as production stamps them from the
  // wiring's clock — injected so a spec about AGES can move time by hand. Pinned by default, so a
  // spec that does not care which instant it reads never reads the wall clock.
  clock: java.time.Clock = tools.SpecClock.Pinned
) extends MovieRepository with MovieChangeFeed with KeyAddressedMovieWrites {
  // Fold titles with the rules the corpus was keyed under, not a process default.

  override def hasScreenings: Boolean = screenings.isDefined
  override def hasSlots:      Boolean = slots.isDefined

  private val store   = mutable.LinkedHashMap.empty[String, StoredMovieRecord]
  // `movies.updatedAt`, stamped on every write the way the Mongo codec stamps it — the
  // catch-up read (`foreachRecordUpdatedSince`) is a range over it, and a fake that did not
  // keep one could only answer that read with everything or nothing.
  private val updatedAtById = mutable.Map.empty[String, java.time.Instant]
  // Its record as `movies` would hand it back: written through the Mongo codec to BSON and read again
  // (`tools.BsonRoundTrip`); the row's title, year and key stay as written.
  private def put(id: String, row: StoredMovieRecord): Unit = {
    val at     = clock.instant()
    given LatestTitleYear = LatestTitleYear.at(at) // each read and write reads it once, as MongoMovieReads does
    val stored = tools.BsonRoundTrip.throughCodec(MovieCodecs.registry.get(classOf[StoredMovieDto]))(StoredMovieDto.fromDomain(id, row.record, at))
    store.put(id, row.copy(record = StoredMovieDto.toDomain(stored, normalizer).record)); updatedAtById.put(id, at); ()
  }
  val upserts         = mutable.ListBuffer.empty[(String, Option[Int], MovieRecord)]
  val deletes         = mutable.ListBuffer.empty[(String, Option[Int])]

  // The enrichment cascade writes from several worker pools at once (TMDB,
  // IMDb, and the four *Ratings stages), so every store access runs on this
  // serial runner. Production's `MongoMovieRepository` gets the same atomicity for
  // free (per-document `$set`/`$unset`, single-document writes are atomic in
  // Mongo); without it here the bare `mutable.Map` loses concurrent updates —
  // e.g. a rating stage's read-modify-write `updateIfPresent` interleaving with
  // a TMDB full-record `upsert` dropped the just-written `metacriticUrl`,
  // making the persisted row order-dependent even though the cache was correct.
  private val serial = new tools.concurrent.SerialRunner

  // Stand-in for Mongo's change stream: any write (in-process or simulated
  // out-of-band) notifies the registered watchers, just like a real change
  // stream fires for every persisted edit — upserts AND deletes. Like the real
  // repository it fans ONE write path out to every registered listener (prod
  // attaches the cache AND the read-model projector); a single-watcher stub
  // would model only one and hide the multiplexing the real cursor now does.
  private val changes = new ChangeStreamFanout[StoredMovieRecord, VenueSlots]("InMemoryMovieRepository")
  // Every dispatch below is a `movies` delivery, the same way the real cursor's `onNext` is.
  override val changeStreamLiveness: ChangeStreamLiveness = ChangeStreamLiveness.opened(clock)
  private def notifyWatcher(id: String, t: String, y: Option[Int], e: MovieRecord): Unit = {
    val _ = changeStreamLiveness.delivered(ChangeStreamLiveness.Movies)
    given LatestTitleYear = LatestTitleYear.of(clock)
    // Watchers get the record a READER would see, not the shrunken `movies` document —
    // the real change stream re-decodes the row and `decodeStitched` puts its slots and
    // showtimes back. A fake that dispatched the stripped record would have every
    // change-stream consumer (the cache, the read-model projector) see films with no
    // cinemas the moment the split was wired.
    changes.dispatchUpsert(StoredMovieDto.fromStorage(id, Some(keyOf(t, y)), e.copy(data = stitchSides(
      FilmId(id), e.data,
      slots.map(_.findAll()).getOrElse(Map.empty),
      screenings.map(_.findAll()).getOrElse(Map.empty))), normalizer))
  }

  private def stripFor(data: Map[Source, SourceData]): Map[Source, SourceData] =
    if (screenings.isDefined) ScreeningsSplit.stripShowtimes(data) else data

  override def watchChanges(
    onUpsert: StoredMovieRecord => Unit,
    onDelete: FilmId => Unit
  ): Option[AutoCloseable] = {
    changeStreamLiveness.watching(ChangeStreamLiveness.Movies)
    Some(changes.register(onUpsert, onDelete))
  }

  seed.foreach { case (t, y, e) => val id = idOf(t, y); put(id, StoredMovieRecord(t, y, e, FilmId(id), Some(keyOf(t, y)))) }

  def enabled: Boolean = true

  // Re-derive `title`/`year` from the stored `_id` + record via
  // `StoredMovieDto.fromStorage` on read — EXACTLY as `MongoMovieRepository`'s
  // codec does (Mongo persists only `_id` + `sourceData`, dropping the title/
  // year columns). A faithful fake must do the same: returning the verbatim
  // upsert title instead hid two real bugs — title `_id`-drift (a row whose
  // display form moved away from its `_id`) and the `displayTitle`-based settle
  // non-determinism — because the fake's title could never drift and was always
  // deterministic where Mongo's re-derivation isn't. The fake differs from Mongo
  // only at the infra boundary (a HashMap, not BSON), never in read semantics.
  def findAll()(using LatestTitleYear): Seq[StoredMovieRecord] = readRows(_ => true)

  /** The rows whose id passes `wanted`, stitched and re-derived — the filter runs BEFORE the
   *  read-side work, as a Mongo filter does, so a range read pays for its matches only. */
  private def readRows(wanted: String => Boolean)(using LatestTitleYear): Seq[StoredMovieRecord] = serial.run {
    val allScreenings = screenings.map(_.findAll()).getOrElse(Map.empty)
    val allSlots      = slots.map(_.findAll()).getOrElse(Map.empty)
    store.iterator.filter { case (id, _) => wanted(id) }.map { case (id, s) =>
      val filmSlots      = allSlots.getOrElse(FilmId(id), Map.empty)
      val filmScreenings = allScreenings.getOrElse(FilmId(id), Map.empty)
      readMemo.get(id) match {
        case Some(m) if m.derivedFrom(s, filmSlots, filmScreenings) => m.row
        case _ =>
          // Stitch FIRST, derive after — `fromStorage` reads the row's title off its cinema
          // slots, and for a migrated film those are in `movie_slots`, not in the stored record.
          // Same order as `MongoMovieRepository.stitchRow`, and for the same reason.
          val row = StoredMovieDto.fromStorage(id, Some(s.key(normalizer)),
            s.record.copy(data = stitchSides(FilmId(id), s.record.data, allSlots, allScreenings)), normalizer)
          readMemo.update(id, InMemoryMovieRepository.ReadMemo(s, filmSlots, filmScreenings, row))
          row
      }
    }.toSeq
  }

  /** The last row `readRows` derived per film, with the inputs it derived it from.
   *
   *  A read's stitch + `fromStorage` derivation is a pure function of the stored row, the
   *  film's slots and its screenings (and this repository's fixed normalizer), so an
   *  unchanged film re-derives to the same row. Without the memo every `findAll` re-derived
   *  EVERY film, which over the fixture corpus was over half the CPU of every end-to-end boot. A write
   *  replaces the stored row (`put`) or its side rows, so the next read misses and
   *  re-derives: nothing a caller can observe changes, only how often it is recomputed. */
  private val readMemo = mutable.HashMap.empty[String, InMemoryMovieRepository.ReadMemo]

  /** Rebuild a row's `data` the way every production reader does: `movie_slots` UNIONED
   *  with whatever the `movies` document still embeds (neither is complete mid-migration),
   *  then showtimes re-injected from `screenings`. Same helpers, same order as
   *  `MongoMovieRepository.decodeStitched`. */
  private def stitchSides(
    id: FilmId,
    embedded: Map[Source, SourceData],
    allSlots: Map[FilmId, Map[String, SourceData]],
    allScreenings: Map[FilmId, Map[String, Seq[models.Showtime]]]
  ): Map[Source, SourceData] = {
    val withSlots = slots.fold(embedded) { _ =>
      val stored = allSlots.getOrElse(id, Map.empty)
      if (stored.isEmpty) embedded else SlotsRepository.merge(embedded, stored)
    }
    screenings.fold(withSlots)(_ =>
      ScreeningsSplit.stitch(withSlots, allScreenings.getOrElse(id, Map.empty)))
  }

  /** Key-addressed writes look the key up in the store DIRECTLY — never through the
   *  checked reads a subclass may be failing on purpose. A spec's seed is an out-of-band
   *  write to the storage itself, and must land whatever the fake is telling the cache
   *  about its reads. */
  override def upsert(t: String, y: Option[Int], e: MovieRecord)(using LatestTitleYear): WriteOutcome = serial.run {
    upsert(FilmId(idOf(t, y)), CacheKey(t, y, normalizer), e)
  }
  override def updateIfPresent(t: String, y: Option[Int], before: MovieRecord, after: MovieRecord)(using LatestTitleYear): Boolean = serial.run {
    updateIfPresent(FilmId(idOf(t, y)), CacheKey(t, y, normalizer), before, after)
  }
  override def delete(t: String, y: Option[Int])(using LatestTitleYear): WriteOutcome = serial.run {
    delete(FilmId(idOf(t, y)))
  }

  /** The stores and stripping `updateIfPresent` plans its writes over: production's rule (`UpdatePlan`), this store's wiring. */
  private val updateSides = new UpdateSides {
    val screenings      = InMemoryMovieRepository.this.screenings
    val slots           = InMemoryMovieRepository.this.slots
    val slotsForStorage = (data: Map[Source, SourceData]) => InMemoryMovieRepository.this.slotsForStorage(data)
  }

  private var enforceIdentity = true

  /** Store a document the unique indexes would refuse today — the legacy data (written before
   *  they existed) and lost races the hydrate's reconcile exists for. Every other write is held
   *  to them, as Mongo holds it. */
  def seedPreIndexDocument(film: FilmId, title: String, year: Option[Int], e: MovieRecord): WriteOutcome = serial.run {
    enforceIdentity = false
    try upsert(film, CacheKey(title, year, normalizer), e) finally enforceIdentity = true
  }

  def upsert(film: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome = serial.run(upsertRow(film, key, e))

  private def upsertRow(film: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome = {
    val id = film.value
    val (t, y) = (key.cleanTitle, key.year)
    val storedKey = StoredMovieRecord.keyFor(key)
    // What the store holds BEFORE this call, for the unchanged-write rule at the end.
    val previous = store.get(id)
    if (refusedByIdentity(id, key, storedKey, e, previous)) return WriteOutcome.IdentityHeld
    val now         = clock.instant()
    val sidesBefore = sideRowsOf(film)
    // Same order as `MongoMovieRepository.upsert`: re-stitch first (a record can arrive
    // stripped for cache residency, and `showtimesOf` would then drop showtimes that
    // `replaceFilm` proceeds to delete), then store the row WITHOUT showtimes and file
    // them under the film id.
    //
    // EVERY DECISION BELOW IS THE SHARED ONE, not a restatement of it. This method used to
    // re-implement the two write rules and had fallen behind production on both: it read slots
    // with the UNCHECKED `findForFilm`, so a failed read returning empty equalled an empty payload
    // and reported "landed" — dropping the film's embedded cinemas with nothing on disk to replace
    // them — and it wrote screenings with an unconditional `replaceFilm`, which deletes the rows an
    // incomplete re-stitch could not see. A spec written against this fake would have asserted the
    // opposite of what production does, which is the whole reason the rules moved into
    // `SlotsRepository.applyFilm` / `ScreeningsSplit.applyFilm`.
    val stitch = screenings.fold(ScreeningsSplit.ReStitched(e.data, Map.empty, FilmRowsRead.Seen))(
      ScreeningsSplit.reStitchChecked(_, film, e.data))
    val restitched = stitch.data
    // Slots go FIRST, and the embedded map is dropped only once they have actually landed —
    // dropping it on a failed slot write is the one way this migration loses a film's
    // cinemas outright.
    val slotPayload = SlotsRepository.slotsOf(restitched)
    val slotsWrite  = slots.map(SlotsRepository.applyFilm(_, film, slotPayload, now))
    val dataForMovies = MoviesUpsert.embeddedSlots(restitched, slotsWrite, stripFor)
    val row = StoredMovieRecord(t, y, e.copy(data = dataForMovies), film, Some(storedKey))
    val screeningsWrite = screenings.map(ScreeningsSplit.applyFilm(_, film, ScreeningsSplit.screeningsOf(restitched), stitch, now))
    upserts.append((t, y, e))
    if (changesAnything(id, storedKey, row, previous, sidesBefore, film, now)) {
      put(id, row)
      notifyWatcher(id, t, y, e)
    }
    WriteOutcome.all(screeningsWrite.toSeq ++ slotsWrite)
  }

  /** The unique indexes' refusal, decided by the SAME rule `MongoMovieRepository.upsert` asks Mongo — before any side
   *  row is written, so a refused write leaves the film as it was. */
  private def refusedByIdentity(id: String, key: CacheKey, storedKey: String, e: MovieRecord, previous: Option[StoredMovieRecord]): Boolean = {
    val identity = (r: StoredMovieRecord) => MoviesUpsert.Identity(Some(r.key(normalizer)), r.record.tmdbId)
    val held = enforceIdentity && MoviesUpsert.identityChanging(previous.map(identity), storedKey, e.tmdbId) &&
      store.exists { case (other, r) => other != id && MoviesUpsert.heldBy(storedKey, e.tmdbId)(identity(r)) }
    // Mongo's upsert says so too; without it a refused write here was silent.
    if (held) InMemoryMovieRepository.logger.error(s"MovieRepository.upsert(${key.cleanTitle}, ${key.year.getOrElse("—")}) refused: another " +
      s"document already holds its key or its tmdbId=${e.tmdbId.getOrElse("?")} — the film keeps its previous document")
    held
  }

  /** An upsert that changes NOTHING writes nothing — `MoviesUpsert.plan`'s rule, the SAME one
   *  `MongoMovieRepository.upsert` acts on (6365b8e95: a byte-identical `replaceOne` still
   *  costs an oplog entry and a change-stream delivery to every consumer). Without it this
   *  fake announced a change for every identical re-write: the unresolved-row TMDB re-try,
   *  which puts back exactly what the row held, read as 283 writes and 282 re-projections
   *  per sweep over the fixture corpus while production wrote none. "Nothing" is the movies
   *  row AND its side rows: a side change alone still notifies, as the side cursors re-deliver
   *  the film in production. */
  private def changesAnything(id: String, storedKey: String, row: StoredMovieRecord, previous: Option[StoredMovieRecord],
                              sidesBefore: SideRows, film: FilmId, now: java.time.Instant): Boolean = {
    val plan = MoviesUpsert.plan(id, storedKey, row.record,
      scala.util.Success(previous.map(p => StoredMovieDto.fromDomain(id, p.key(normalizer), p.record, now))), now)
    // Inline showtimes compared too: the document `plan` compares carries none, which is right
    // when they live in `screenings` and wrong for a fake with no screenings store, where they
    // are part of the row — a board coming back on screen is a change there. (`SourceData`'s
    // own equality is showtime-agnostic by design, so the row cannot be compared whole.)
    val inlineShowtimesMoved = screenings.isEmpty &&
      !previous.map(_.record.data).map(ScreeningsSplit.showtimesOf).contains(ScreeningsSplit.showtimesOf(row.record.data))
    !plan.unchanged || inlineShowtimesMoved || sideRowsOf(film) != sidesBefore
  }

  // What each wired store answers for the film — an unread store answers None both times, so it never reads as a change.
  private type SideRows = (Option[Option[Map[String, SourceData]]], Option[Option[Map[String, ListedShowtimes]]])
  private def sideRowsOf(id: FilmId): SideRows =
    (slots.map(_.findForFilmChecked(id).answered), screenings.map(_.findListedForFilmChecked(id).answered))

  def updateIfPresent(film: FilmId, key: CacheKey, before: MovieRecord, after: MovieRecord): Boolean = serial.run {
    val id = film.value
    val (t, y) = (key.cleanTitle, key.year)
    store.get(id) match {
      case None => false
      case Some(stored) =>
        // The SAME plan production writes: slot changes to `movie_slots`, showtime changes to `screenings`, and a
        // `movies` patch carrying neither (`UpdatePlan.between`); only the fields where `before` and `after` differ
        // overwrite the stored row, which the audit-clobber race specs depend on.
        val plan = UpdatePlan.between(updateSides, before, after)
        // Nothing changed — skip the write + change notification, exactly as MongoMovieRepository does.
        if (plan.isEmpty) true
        else {
          // Side rows first: the watcher is told of the row as a reader would see it, slots and showtimes stitched in.
          // As production: a side write that failed means the store does not hold `after`.
          val sideOutcome = plan.applySideWrites(film, updateSides, clock.instant())
          // A side-collection-only change leaves the `movies` row and its `updatedAt` alone, as production's does; its
          // side cursors still re-deliver the film (MovieChangeStream), so the watchers hear of it all the same.
          if (!plan.patch.isEmpty) {
            val merged = plan.patch.applyTo(stored.record)
            put(id, StoredMovieRecord(t, y, merged, film, Some(StoredMovieRecord.keyFor(key))))
            upserts.append((t, y, merged))
            notifyWatcher(id, t, y, merged)
          } else if (sideOutcome == WriteOutcome.Written) notifyWatcher(id, t, y, stored.record)
          sideOutcome == WriteOutcome.Written
        }
    }
  }

  def delete(film: FilmId): WriteOutcome = serial.run {
    val id = film.value
    updatedAtById.remove(id)
    readMemo.remove(id)
    store.remove(id).fold[WriteOutcome](WriteOutcome.Written) { removed =>
      // the cascade the real repository owns
      val sideDeletes = screenings.map(_.deleteFilm(film)) ++ slots.map(_.deleteFilm(film))
      deletes.append((removed.title, removed.year))
      val _ = changeStreamLiveness.delivered(ChangeStreamLiveness.Movies)
      changes.dispatchDelete(film)
      WriteOutcome.all(sideDeletes)
    }
  }

  /** The SAME sweep `MongoMovieRepository` runs — `StrandedSideRows.sweep` decides what is
   *  stranded and what a failed read forbids; this store only supplies its live ids. An
   *  in-memory scan cannot stop short, so it is always complete. */
  override def deleteStrandedSideRows(): StrandedSideRows = serial.run {
    StrandedSideRows.sweep(screenings, slots, liveIds = () => Some(store.keySet.iterator.map(FilmId(_)).toSet))
  }

  /** THE SLOTS-ONLY SCAN, WITHOUT SHOWTIMES — as `MongoMovieRepository` does under the
   *  read/write split, and NOT as the trait's default does (which hands back a fully
   *  stitched row). The difference is not cosmetic: `ReadModelProjection.screeningIds`
   *  answers a different question when a slot carries no showtimes, and a fake that
   *  stitched them made the read-model sweep look convergent in every spec while
   *  production re-projected the same ~333 Polish rows every 30 minutes (2026-09-08).
   *  A repository with no screenings store is not split, so it stitches as before. */
  override def foreachRecordWithSlots(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome = {
    findAll().foreach(row => f(if (screenings.isEmpty) row else row.copy(record = row.record.copy(data = ScreeningsSplit.stripShowtimes(row.record.data)))))
    tools.ScanOutcome.complete
  }

  /** The same range read as Mongo's, over the stamp kept above: strictly after `since`. */
  override def foreachRecordUpdatedSince(since: java.time.Instant)(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome = {
    readRows(id => updatedAtById.get(id).exists(_.isAfter(since))).foreach(f)
    tools.ScanOutcome.complete
  }

  def close(): Unit = ()

  /** Out-of-band write straight to the store, bypassing `upsert`'s split routing AND the
   *  change notification.
   *
   *  It is the only way to produce a film whose cinemas are still EMBEDDED in the `movies`
   *  document — the state of every row nothing has rewritten since the slots split landed.
   *  `upsert` cannot make one, because it moves the slots out and empties the embedded map
   *  by design. A running cache is deliberately NOT notified: the point of the state is a
   *  cache whose view disagrees with the store. */
  def putEmbeddedOutOfBand(t: String, y: Option[Int], e: MovieRecord): Unit = serial.run {
    val id = idOf(t, y)
    put(id, StoredMovieRecord(t, y, e, FilmId(id), Some(keyOf(t, y))))
  }

  /** Out-of-band edit: drop the `filmwebUrl` + `filmwebRating` for the row.
   *  Used by tests that simulate `FilmwebUrlAudit` mutating Mongo while a
   *  running cache holds stale values. */
  def dropFilmwebUrl(t: String, y: Option[Int]): Unit = {
    val id = idOf(t, y)
    store.get(id).foreach { s =>
      val updated = s.record.copy(filmwebUrl = None, filmwebRating = None)
      put(id, s.copy(record = updated))
      notifyWatcher(id, t, y, updated)
    }
  }

  private def keyOf(t: String, y: Option[Int]): String = StoredMovieRecord.keyFor(t, y, normalizer)

  /** The id of the row stored under this key, else the key's legacy id — what an
   *  out-of-band write (a seed, a simulated Mongo edit) files a row under when no row
   *  holds the key yet, the same shape a document written before ids existed has. */
  private def idOf(t: String, y: Option[Int]): String = {
    val k = keyOf(t, y)
    store.collectFirst { case (id, r) if r.key(normalizer) == k => id }.getOrElse(k)
  }
}

object InMemoryMovieRepository {
  private val logger = play.api.Logger(classOf[InMemoryMovieRepository])

  /** The repository with production's storage split wired: showtimes and the per-cinema slots in their own in-memory collections. */
  def withSideRows(normalizer: services.titles.TitleNormalizer, clock: java.time.Clock = tools.SpecClock.Pinned): InMemoryMovieRepository =
    new InMemoryMovieRepository(screenings = Some(new InMemoryScreeningsRepository()), slots = Some(new InMemorySlotsRepository()),
      normalizer = normalizer, clock = clock)

  /** A repository whose FIRST scan of records with slots, once it completes, runs `afterScan` on the repository itself: a
   *  write landing just after a scan has read. The flag says it ran. Split storage when `screenings` and `slots` are given. */
  def afterFirstScan(normalizer: services.titles.TitleNormalizer, screenings: Option[ScreeningsRepository] = None,
                     slots: Option[SlotsRepository] = None)(afterScan: InMemoryMovieRepository => Unit): (InMemoryMovieRepository, java.util.concurrent.atomic.AtomicBoolean) = {
    val ran = new java.util.concurrent.atomic.AtomicBoolean(false)
    val repository = new InMemoryMovieRepository(screenings = screenings, slots = slots, normalizer = normalizer) {
      override def foreachRecordWithSlots(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome = {
        val complete = super.foreachRecordWithSlots(f)
        if (ran.compareAndSet(false, true)) afterScan(this)
        complete
      }
    }
    (repository, ran)
  }

  /** See `readMemo`. The stored row and the slot map are compared by REFERENCE: `put`
   *  stores a fresh row on every write and the in-memory slot store replaces a film's map
   *  whenever a slot changes, while `SourceData`'s own equality ignores showtimes, so `==`
   *  could call two different slot maps equal. A slot store that hands back a fresh map on
   *  every read only costs a re-derive. The screenings map is rebuilt on every
   *  `findAll`, so it is compared by value — `Showtime` is a plain case class. */
  private final case class ReadMemo(
    stored:     StoredMovieRecord,
    slots:      Map[String, SourceData],
    screenings: Map[String, Seq[models.Showtime]],
    row:        StoredMovieRecord
  ) {
    def derivedFrom(s: StoredMovieRecord, filmSlots: Map[String, SourceData], filmScreenings: Map[String, Seq[models.Showtime]]): Boolean =
      (stored eq s) && (slots eq filmSlots) && screenings == filmScreenings
  }
}
