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
abstract class CountingSlotKeyedRows(underlying: SlotKeyedRows) extends SlotKeyedRows {
  /** Whole-film rewrites — `MovieRepository.upsert`'s write path. */
  final val replaceFilmCalls = new AtomicInteger(0)
  /** Batched per-page reads — what a corpus scan issues, one per page. */
  final val batchReadCalls   = new AtomicInteger(0)
  /** Whole-collection reads — what a scan must NEVER issue. */
  final val findAllCalls     = new AtomicInteger(0)
  /** Whole-FILM reads — every row of one film: what a write of the film whole issues, a patch of it must not. */
  final val filmReadCalls    = new AtomicInteger(0)
  /** Every write of any shape that reached the store. */
  final val writes           = new AtomicInteger(0)

  /** `call`, counted by `counter`. */
  protected final def counted[A](counter: AtomicInteger)(call: => A): A = { counter.incrementAndGet(); call }

  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = counted(writes)(underlying.deleteSlot(filmId, slotKey))
  def deleteFilm(filmId: FilmId): WriteOutcome                  = counted(writes)(underlying.deleteFilm(filmId))
  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]          = underlying.filmIdsChecked()
  def deleteFilms(filmIds: Set[FilmId]): Long                   = counted(writes)(underlying.deleteFilms(filmIds))
  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]]        = underlying.rowIdsChecked()
  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]] = underlying.rowWrittenAtChecked()
  def deleteRows(ids: Set[SideRowId]): Long                     = counted(writes)(underlying.deleteRows(ids))
  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    underlying.watchApplied(onChange, demand)
  override def close(): Unit = underlying.close()

  final def reset(): Unit = Seq(replaceFilmCalls, batchReadCalls, findAllCalls, filmReadCalls, writes).foreach(_.set(0))
}

final class CountingScreeningsRepository(underlying: ScreeningsRepository) extends CountingSlotKeyedRows(underlying) with ScreeningsRepository {
  def replaceFilm(filmId: FilmId, slots: Map[String, ListedShowtimes], at: java.time.Instant,
                  stored: Option[Map[String, ListedShowtimes]] = None): WriteOutcome =
    counted(replaceFilmCalls)(counted(writes)(underlying.replaceFilm(filmId, slots, at, stored)))
  def findListedForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, ListedShowtimes]] =
    counted(filmReadCalls)(underlying.findListedForFilmChecked(filmId))
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, Seq[Showtime]]]] =
    counted(batchReadCalls)(underlying.findForFilmsChecked(filmIds))
  def findAll(): Map[FilmId, Map[String, Seq[Showtime]]] = counted(findAllCalls)(underlying.findAll())
  def upsertSlot(filmId: FilmId, slotKey: String, row: ListedShowtimes, at: java.time.Instant): WriteOutcome =
    counted(writes)(underlying.upsertSlot(filmId, slotKey, row, at))
  def restampSlot(filmId: FilmId, slotKey: String, listingKey: ListingKey, at: java.time.Instant): WriteOutcome =
    counted(writes)(underlying.restampSlot(filmId, slotKey, listingKey, at))
}

/** The slots twin of [[CountingScreeningsRepository]]. */
final class CountingSlotsRepository(underlying: SlotsRepository) extends CountingSlotKeyedRows(underlying) with SlotsRepository {
  def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, SourceData]] =
    counted(filmReadCalls)(underlying.findForFilmChecked(filmId))
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] =
    counted(batchReadCalls)(underlying.findForFilmsChecked(filmIds))
  def findAllChecked(): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] = counted(findAllCalls)(underlying.findAllChecked())
  def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                  stored: Option[Map[String, SourceData]] = None): WriteOutcome =
    counted(replaceFilmCalls)(counted(writes)(underlying.replaceFilm(filmId, slots, at, stored)))
  def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    counted(writes)(underlying.upsertSlot(filmId, slotKey, slot, at))
}
