package services.movies

import models.{FilmId, ListingKey, Showtime, SourceData}

/**
 * Forwarding bases for the two side-collection stores: each forwards the WHOLE repository
 * contract to `underlying` — the trait defaults included — so a decorator overrides only what
 * it changes ([[CountingSlotKeyedRows]], [[UnreadableScreeningsRepository]]).
 *
 * A member left to a trait default silently swaps the real store's shape for the fallback:
 * the batched `upsertSlots` for a per-slot loop, the row-level `watchRowsApplied` for film ids,
 * a venue read for a whole-film read. `SideRepositoryDecoratorsSpec` holds each of them.
 */
abstract class ForwardingSlotKeyedRows(underlying: SlotKeyedRows) extends SlotKeyedRows {
  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]                            = underlying.filmIdsChecked()
  def deleteFilms(filmIds: Set[FilmId]): Long                                     = underlying.deleteFilms(filmIds)
  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]]                          = underlying.rowIdsChecked()
  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]] = underlying.rowWrittenAtChecked()
  def deleteRows(ids: Set[SideRowId]): Long                                       = underlying.deleteRows(ids)
  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome                   = underlying.deleteSlot(filmId, slotKey)
  def deleteFilm(filmId: FilmId): WriteOutcome                                    = underlying.deleteFilm(filmId)
  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    underlying.watchApplied(onChange, demand)
  override def watchRowsApplied(onChange: (SideRowId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    underlying.watchRowsApplied(onChange, demand)
  // Load-bearing: a decorator that swallows `close` leaves the underlying cursor open, and a stray cursor on the same
  // collection is exactly what a resume-token test cannot survive (`MovieRepositoryIntegrationSpec`'s screenings-resume case).
  override def close(): Unit = underlying.close()
}

abstract class ForwardingScreeningsRepository(underlying: ScreeningsRepository) extends ForwardingSlotKeyedRows(underlying) with ScreeningsRepository {
  def findListedForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, ListedShowtimes]] = underlying.findListedForFilmChecked(filmId)
  override def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, Seq[Showtime]]] = underlying.findForFilmChecked(filmId)
  override def findAtCinemasChecked(filmId: FilmId, cinemas: Set[String]): tools.ReadOutcome[Map[String, Seq[Showtime]]] =
    underlying.findAtCinemasChecked(filmId, cinemas)
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, Seq[Showtime]]]] =
    underlying.findForFilmsChecked(filmIds)
  def findAll(): Map[FilmId, Map[String, Seq[Showtime]]] = underlying.findAll()
  def replaceFilm(filmId: FilmId, slots: Map[String, ListedShowtimes], at: java.time.Instant,
                  stored: Option[Map[String, ListedShowtimes]] = None): WriteOutcome = underlying.replaceFilm(filmId, slots, at, stored)
  def upsertSlot(filmId: FilmId, slotKey: String, row: ListedShowtimes, at: java.time.Instant): WriteOutcome =
    underlying.upsertSlot(filmId, slotKey, row, at)
  def restampSlot(filmId: FilmId, slotKey: String, listingKey: ListingKey, at: java.time.Instant): WriteOutcome =
    underlying.restampSlot(filmId, slotKey, listingKey, at)
}

abstract class ForwardingSlotsRepository(underlying: SlotsRepository) extends ForwardingSlotKeyedRows(underlying) with SlotsRepository {
  def findForFilmChecked(filmId: FilmId): tools.ReadOutcome[Map[String, SourceData]] = underlying.findForFilmChecked(filmId)
  override def findAtCinemasChecked(filmId: FilmId, cinemas: Set[String]): tools.ReadOutcome[Map[String, SourceData]] =
    underlying.findAtCinemasChecked(filmId, cinemas)
  override def findForFilmsChecked(filmIds: Set[FilmId]): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] =
    underlying.findForFilmsChecked(filmIds)
  def findAllChecked(): tools.ReadOutcome[Map[FilmId, Map[String, SourceData]]] = underlying.findAllChecked()
  def replaceFilm(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant,
                  stored: Option[Map[String, SourceData]] = None): WriteOutcome = underlying.replaceFilm(filmId, slots, at, stored)
  def upsertSlot(filmId: FilmId, slotKey: String, slot: SourceData, at: java.time.Instant): WriteOutcome =
    underlying.upsertSlot(filmId, slotKey, slot, at)
  override def upsertSlots(filmId: FilmId, slots: Map[String, SourceData], at: java.time.Instant): WriteOutcome =
    underlying.upsertSlots(filmId, slots, at)
}
