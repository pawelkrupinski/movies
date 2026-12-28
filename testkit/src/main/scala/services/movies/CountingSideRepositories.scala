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
 * Every method delegates (the [[ForwardingScreeningsRepository]] / [[ForwardingSlotsRepository]]
 * bases forward the WHOLE contract, defaults included); the counters are the only behaviour. Each
 * spec reads the counters it cares about and ignores the rest, so a new question needs a counter
 * here rather than a fourth decorator. A member left to the trait default would swap the real
 * store's batched write, row-level watch or venue read for the fallback and make the decorator a
 * different repository from the one under test (`SideRepositoryDecoratorsSpec`).
 */
trait CountingSlotKeyedRows extends ForwardingSlotKeyedRows {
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

  override def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = counted(writes)(super.deleteSlot(filmId, slotKey))
  override def deleteFilm(filmId: FilmId): WriteOutcome                  = counted(writes)(super.deleteFilm(filmId))
  override def deleteFilms(filmIds: Set[FilmId]): Long                   = counted(writes)(super.deleteFilms(filmIds))
  override def deleteRows(ids: Set[SideRowId]): Long                     = counted(writes)(super.deleteRows(ids))

  final def reset(): Unit = Seq(replaceFilmCalls, batchReadCalls, findAllCalls, filmReadCalls, writes).foreach(_.set(0))
}

final class CountingScreeningsRepository(underlying: ScreeningsRepository) extends ForwardingScreeningsRepository(underlying) with CountingSlotKeyedRows {
  override def replaceFilm(filmId: FilmId, slots: Map[String, ListedShowtimes], at: java.time.Instant,
                           stored: Option[Map[String, ListedShowtimes]] = None): WriteOutcome =
    counted(replaceFilmCalls)(counted(writes)(super.replaceFilm(filmId, slots, at, stored)))
  override def findListedForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, ListedShowtimes]] =
    counted(filmReadCalls)(super.findListedForFilmChecked(filmId))
  override def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, Seq[Showtime]]] =
    counted(filmReadCalls)(super.findForFilmChecked(filmId))
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, Seq[Showtime]]]] =
    counted(batchReadCalls)(super.findForFilmsChecked(filmIds))
  override def findAll(): Map[FilmId, Map[String, Seq[Showtime]]] = counted(findAllCalls)(super.findAll())
  override def upsertSlot(filmId: FilmId, slotKey: String, row: ListedShowtimes, at: java.time.Instant): WriteOutcome =
    counted(writes)(super.upsertSlot(filmId, slotKey, row, at))
  override def restampSlot(filmId: FilmId, slotKey: String, listingKey: ListingKey, at: java.time.Instant): WriteOutcome =
    counted(writes)(super.restampSlot(filmId, slotKey, listingKey, at))
}

/** The slots twin of [[CountingScreeningsRepository]]. `upsertSlots` is counted ONCE, as the batched store pays it, and
 *  not at all for an empty batch, which the store answers without touching its collection (`UpdatePlan` hands one over
 *  whenever a patch moves no slot). */
final class CountingSlotsRepository(underlying: SlotsRepository) extends ForwardingSlotsRepository(underlying) with CountingSlotKeyedRows {
  override def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, SourceData]] =
    counted(filmReadCalls)(super.findForFilmChecked(filmId))
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] =
    counted(batchReadCalls)(super.findForFilmsChecked(filmIds))
  override def findAllChecked(): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] = counted(findAllCalls)(super.findAllChecked())
  override def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                           stored: Option[Map[String, SourceData]] = None): WriteOutcome =
    counted(replaceFilmCalls)(counted(writes)(super.replaceFilm(filmId, slots, at, stored)))
  override def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    counted(writes)(super.upsertSlot(filmId, slotKey, slot, at))
  override def upsertSlots(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant): WriteOutcome =
    if slots.isEmpty then super.upsertSlots(filmId, slots, at) else counted(writes)(super.upsertSlots(filmId, slots, at))
}
