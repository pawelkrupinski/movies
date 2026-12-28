package services.movies

import java.util.concurrent.atomic.AtomicBoolean

import models.{CacheKey, FilmId, StoredMovieRecord}
import models.{MovieRecord, Showtime, SourceData}
import services.titles.TitleNormalizer
import tools.contracts.FailsOnPurpose

/**
 * Test doubles for the ONE thing every "checked" read contract exists to express: a read
 * that did not see the whole collection.
 *
 * The bugs these pin are all the same shape — a failed read returns an empty collection,
 * a caller reads that emptiness as "there is nothing there", and acts destructively on it:
 * a film served with no cinemas, a verifier crying corpus-wide FATAL, a reaper deleting
 * the rows it simply failed to read. The only way to test that a caller HONOURS the
 * completeness flag is to hand it a store that reports false, so both doubles live here
 * rather than being re-declared per spec.
 */

/** A [[SlotsRepository]] whose per-film and whole-collection reads fail — empty result, `complete = false`
 *  (its id reads answer). Writes still land, so a spec can seed state and then fail only the read. */
class UnreadableSlotsRepository extends InMemorySlotsRepository() with FailsOnPurpose {
  override def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, SourceData]] = UnreadableRepositories.failed
  override def findAllChecked(): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]]     = UnreadableRepositories.failed
}

/** A [[ScreeningsRepository]] whose reads always fail — empty result, `complete = false` —
 *  while every write, the change stream and `close` are forwarded to `store` (the forwarding
 *  base), so a spec can seed real screenings and then fail only the reads. Decorates rather than
 *  extends the in-memory store so an integration spec can fail the read in front of the REAL
 *  Mongo repository.
 *
 *  Every read is overridden by name: the base forwards the derived reads too, so overriding
 *  one would no longer fail the others. `findAll` is the exception, still the store's own. The id
 *  reads fail like the rest: the stranded-row sweep must skip this store, not clear it on the
 *  strength of an id list it never saw. */
class UnreadableScreeningsRepository(store: ScreeningsRepository = new InMemoryScreeningsRepository())
  extends ForwardingScreeningsRepository(store) with FailsOnPurpose {
  override def findListedForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, ListedShowtimes]] = UnreadableRepositories.failed
  override def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, Seq[Showtime]]]        = UnreadableRepositories.failed
  override def findAtCinemasChecked(filmId: FilmId, cinemas: Set[String]): tools.ReadOutcome[Map[String, Seq[Showtime]]] = UnreadableRepositories.failed
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, Seq[Showtime]]]]  = UnreadableRepositories.failed
  override def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]                                           = UnreadableRepositories.failed
  override def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]]                                         = UnreadableRepositories.failed
  override def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]]                = UnreadableRepositories.failed
}

/** A write that failed the way a caught repository exception reports it — for the
 *  doubles below, which have no store to throw from. */
object SimulatedWriteFailure {
  def apply(collection: String, op: String): WriteOutcome =
    WriteOutcome.Failed(collection, op, new RuntimeException(s"simulated $collection.$op failure"))
}

/** A [[SlotsRepository]] whose WRITES always fail. The mirror-image guard: `upsert` may
 *  only drop a film's embedded copy once its slots have actually landed, so a store that
 *  reports every write as failed is what proves the embedded copy is kept. */
class UnwritableSlotsRepository extends InMemorySlotsRepository() with FailsOnPurpose {
  override def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                           stored: Option[Map[String, SourceData]] = None): WriteOutcome =
    SimulatedWriteFailure(SlotsRepository.Collection, "replaceFilm")
  override def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    SimulatedWriteFailure(SlotsRepository.Collection, "upsertSlot")
  override def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome =
    SimulatedWriteFailure(SlotsRepository.Collection, "deleteSlot")
}

/** A [[MovieRepository]] whose corpus scan stops short: it delivers `delivered` rows and
 *  then reports the scan INCOMPLETE, exactly as a keyset batch that exhausted its retries
 *  does. `delivered` defaults to none — the shape where a caller sees `films = 0` and must
 *  not mistake it for an empty corpus. */
class IncompleteScanMovieRepository(delivered: Seq[(String, Option[Int], MovieRecord)] = Seq.empty,
                                    titleNormalizer: TitleNormalizer)
  extends InMemoryMovieRepository(delivered, normalizer = titleNormalizer) with FailsOnPurpose {
  override def foreachRecord(f: StoredMovieRecord => Unit)(using services.evidence.LatestTitleYear): tools.ScanOutcome =
    super.foreachRecord(f).andThen(tools.ScanOutcome.of(whole = false, "the corpus scan stops short on purpose"))
}

/** A [[ScreeningsRepository]] whose WRITES fail. A caller that copies rows to a new id and
 *  then deletes the old ones must verify the copy landed; a Mongo transaction would not
 *  save it, since the repository catches the exception and nothing rolls back. */
class UnwritableScreeningsRepository extends InMemoryScreeningsRepository() with FailsOnPurpose {
  /** Populate a film's rows, bypassing the write block — so a spec can set up the state a
   *  failed copy is supposed to preserve. */
  def seed(filmId: FilmId, slots: Map[String, ListedShowtimes]): Unit = {
    val _ = super.replaceFilm(filmId, slots, tools.SpecClock.PinnedInstant) // the seed is set up, not judged
  }
  override def replaceFilm(filmId: FilmId, slots: Map[String, ListedShowtimes], at: java.time.Instant,
                           stored: Option[Map[String, ListedShowtimes]] = None): WriteOutcome =
    SimulatedWriteFailure(ScreeningsRepository.Collection, "replaceFilm")
  override def upsertSlot(filmId: FilmId, slotKey: String, row: ListedShowtimes, at: java.time.Instant): WriteOutcome =
    SimulatedWriteFailure(ScreeningsRepository.Collection, "upsertSlot")
}

/** A [[MovieRepository]] whose BY-ID read fails while the row is genuinely there, and whose
 *  every other operation is real. The shape a Mongo timeout or a slot-read failure produces:
 *  `findByIdChecked` answers a failed read, and a caller that only looks at the `None` sees
 *  a film that does not exist.
 *
 *  `findAll` deliberately keeps working — the corruption this exposes is a WRITE built on a
 *  failed point read, so the spec must still be able to see what the write did. */
class UnreadableByIdMovieRepository(seed: Seq[(String, Option[Int], MovieRecord)] = Seq.empty,
                                    keyReadsFail: Boolean = true,
                                    titleNormalizer: TitleNormalizer)
  extends InMemoryMovieRepository(seed, normalizer = titleNormalizer) with FailsOnPurpose {
  val failing = new AtomicBoolean(true)
  override def findByIdChecked(id: FilmId)(using services.evidence.LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    if failing.get then UnreadableRepositories.failed else super.findByIdChecked(id)
  /** `keyReadsFail = false` fails only the by-ID read: the key lookup answers, and a
   *  caller then asks whether a candidate id is free — the read that must not pass. */
  override def findByKeyChecked(key: CacheKey)(using services.evidence.LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    if failing.get && keyReadsFail then UnreadableRepositories.failed else super.findByKeyChecked(key)
}

/** A [[MovieRepository]] whose whole-record `upsert` is DECLINED while `declining` — what
 *  `MongoMovieRepository.upsert` answers when another document already holds the key or
 *  tmdbId ([[WriteOutcome.IdentityHeld]]): nothing threw, and nothing was written. Every other
 *  operation is real. */
class IdentityHeldMovieRepository(titleNormalizer: TitleNormalizer)
  extends InMemoryMovieRepository(normalizer = titleNormalizer) with FailsOnPurpose {
  val declining = new AtomicBoolean(true)
  override def upsert(film: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome =
    if declining.get then WriteOutcome.IdentityHeld else super.upsert(film, key, e)
}

/** The exception a write THROWS in the doubles below — the 2026-09-24 incident's shape, a
 *  codec that could not encode the document. */
private[movies] object SimulatedCodecFailure {
  def apply(): Throwable = new org.bson.codecs.configuration.CodecConfigurationException("simulated codec failure")
}

/** A [[MovieRepository]] whose whole-record `upsert` THROWS while `failing` — the incident
 *  shape — routed through [[RepositoryWrite]] exactly as `MongoMovieRepository`'s writes
 *  are, so the failure is logged, counted and reported the production way rather than by a
 *  rule this double would have to restate. */
class ThrowingUpsertMovieRepository(metrics: RepositoryWriteMetrics,
                                    screenings: Option[ScreeningsRepository] = None,
                                    slots: Option[SlotsRepository] = None,
                                    titleNormalizer: TitleNormalizer)
  extends InMemoryMovieRepository(screenings = screenings, slots = slots, normalizer = titleNormalizer) with FailsOnPurpose {
  val failing = new AtomicBoolean(true)
  private val log = play.api.Logger(getClass)
  override def upsert(film: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome =
    RepositoryWrite.attempt(MovieRepository.Collection, "upsert", s"upsert(${key.cleanTitle})", metrics, log) {
      if failing.get then throw SimulatedCodecFailure() else super.upsert(film, key, e)
    }
}

/** A [[SlotsRepository]] whose per-slot and whole-film writes THROW while `failing`, through
 *  [[RepositoryWrite]] like `MongoSlotsRepository`'s. */
class ThrowingSlotsRepository(metrics: RepositoryWriteMetrics) extends InMemorySlotsRepository() with FailsOnPurpose {
  val failing = new AtomicBoolean(true)
  private val log = play.api.Logger(getClass)
  private def write(op: String)(body: => WriteOutcome): WriteOutcome =
    RepositoryWrite.attempt(SlotsRepository.Collection, op, s"slots.$op", metrics, log) {
      if failing.get then throw SimulatedCodecFailure() else body
    }
  override def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                           stored: Option[Map[String, SourceData]] = None): WriteOutcome =
    write("replaceFilm")(super.replaceFilm(filmId, slots, at, stored))
  override def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    write("upsertSlot")(super.upsertSlot(filmId, slotKey, slot, at))
}

object UnreadableRepositories {
  /** What a read that fails on purpose answers. */
  def failed: tools.ReadOutcome[Nothing] =
    tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new java.io.IOException("unreadable on purpose")))
}
