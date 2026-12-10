package services.movies

import java.util.concurrent.atomic.AtomicInteger

import models.{FilmId, ListingKey, Showtime, SourceData}

/**
 * Pass-through decorators over the two side-collection stores that COUNT which read and
 * write shapes their caller reached for.
 *
 * Three copies of this had appeared across the integration specs — one counting whole-
 * collection versus batched reads for the paging guard, one counting whole-film rewrites,
 * one counting the batch read to prove a scan skipped it — each re-declaring every other
 * method just to delegate it. They all broke together the first time either trait grew a
 * parameter, which is the usual argument for having one.
 *
 * Shared from testkit because the fixpoint ledger (`tools.ChurnLedger`) needs the same
 * count the paging and rewrite guards do: `writes` is every write that reached the store,
 * which is what a pass over unchanged input must not produce — the in-memory stores ring
 * their change listeners only on a REAL change, so an identical rewrite (the
 * `43b595136` shape: Mongo still pays for it) is visible only here.
 *
 * Every method delegates; the counters are the only behaviour. Each spec reads the counters
 * it cares about and ignores the rest, so a new question needs a counter here rather than a
 * fourth decorator. `findForFilmsChecked` and `watch` are delegated EXPLICITLY rather than
 * inherited: the trait defaults are the un-batched / un-pushed fallbacks, and silently
 * swapping the real store's batch read for a per-id loop would make the decorator a
 * different repository from the one under test.
 */
final class CountingScreeningsRepository(underlying: ScreeningsRepository) extends ScreeningsRepository {
  /** Whole-film rewrites — `MovieRepository.upsert`'s write path. */
  val replaceFilmCalls = new AtomicInteger(0)
  /** Batched per-page reads — what a corpus scan issues, one per page. */
  val batchReadCalls   = new AtomicInteger(0)
  /** Whole-collection reads — what a scan must NEVER issue. */
  val findAllCalls     = new AtomicInteger(0)
  /** Whole-FILM reads — every screening of one film: what a write of the film whole issues, a patch of it must not. */
  val filmReadCalls    = new AtomicInteger(0)
  /** Every write of any shape that reached the store. */
  val writes           = new AtomicInteger(0)
  private def write[A](body: => A): A = { writes.incrementAndGet(); body }

  def replaceFilm(filmId: FilmId, slots: Map[String, ListedShowtimes], at: java.time.Instant,
                  stored: Option[Map[String, ListedShowtimes]] = None): WriteOutcome = {
    replaceFilmCalls.incrementAndGet()
    write(underlying.replaceFilm(filmId, slots, at, stored))
  }

  def findListedForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, ListedShowtimes]] = {
    filmReadCalls.incrementAndGet()
    underlying.findListedForFilmChecked(filmId)
  }
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, Seq[Showtime]]]] = {
    batchReadCalls.incrementAndGet()
    underlying.findForFilmsChecked(filmIds)
  }
  def findAll(): Map[FilmId, Map[String, Seq[Showtime]]] = {
    findAllCalls.incrementAndGet()
    underlying.findAll()
  }
  def upsertSlot(filmId: FilmId, slotKey: String, row: ListedShowtimes, at: java.time.Instant): WriteOutcome =
    write(underlying.upsertSlot(filmId, slotKey, row, at))
  def restampSlot(filmId: FilmId, slotKey: String, listingKey: ListingKey, at: java.time.Instant): WriteOutcome =
    write(underlying.restampSlot(filmId, slotKey, listingKey, at))
  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = write(underlying.deleteSlot(filmId, slotKey))
  def deleteFilm(filmId: FilmId): WriteOutcome                  = write(underlying.deleteFilm(filmId))
  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]          = underlying.filmIdsChecked()
  def deleteFilms(filmIds: Set[FilmId]): Long           = write(underlying.deleteFilms(filmIds))
  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]]           = underlying.rowIdsChecked()
  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]] = underlying.rowWrittenAtChecked()
  def deleteRows(ids: Set[SideRowId]): Long                = write(underlying.deleteRows(ids))
  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    underlying.watchApplied(onChange, demand)
  override def close(): Unit = underlying.close()

  def reset(): Unit = { replaceFilmCalls.set(0); batchReadCalls.set(0); findAllCalls.set(0); filmReadCalls.set(0); writes.set(0) }
}

/** The slots twin of [[CountingScreeningsRepository]]. */
final class CountingSlotsRepository(underlying: SlotsRepository) extends SlotsRepository {
  val replaceFilmCalls = new AtomicInteger(0)
  val batchReadCalls   = new AtomicInteger(0)
  val findAllCalls     = new AtomicInteger(0)
  val filmReadCalls    = new AtomicInteger(0)
  val writes           = new AtomicInteger(0)
  private def write[A](body: => A): A = { writes.incrementAndGet(); body }

  def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, SourceData]] = {
    filmReadCalls.incrementAndGet()
    underlying.findForFilmChecked(filmId)
  }
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] = {
    batchReadCalls.incrementAndGet()
    underlying.findForFilmsChecked(filmIds)
  }
  def findAllChecked(): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] = {
    findAllCalls.incrementAndGet()
    underlying.findAllChecked()
  }
  def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                  stored: Option[Map[String, SourceData]] = None): WriteOutcome = {
    replaceFilmCalls.incrementAndGet()
    write(underlying.replaceFilm(filmId, slots, at, stored))
  }
  def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    write(underlying.upsertSlot(filmId, slotKey, slot, at))
  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = write(underlying.deleteSlot(filmId, slotKey))
  def deleteFilm(filmId: FilmId): WriteOutcome                  = write(underlying.deleteFilm(filmId))
  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]          = underlying.filmIdsChecked()
  def deleteFilms(filmIds: Set[FilmId]): Long           = write(underlying.deleteFilms(filmIds))
  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]]           = underlying.rowIdsChecked()
  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]] = underlying.rowWrittenAtChecked()
  def deleteRows(ids: Set[SideRowId]): Long                = write(underlying.deleteRows(ids))
  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    underlying.watchApplied(onChange, demand)
  override def close(): Unit                            = underlying.close()

  def reset(): Unit = { replaceFilmCalls.set(0); batchReadCalls.set(0); findAllCalls.set(0); filmReadCalls.set(0); writes.set(0) }
}
