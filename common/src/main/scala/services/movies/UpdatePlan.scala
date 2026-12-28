package services.movies

import models.{FilmId, MovieRecord, Source, SourceData}

/** What an update of a stored film writes: the `movies` patch, the showtimes deltas and the slot deltas ([[InPlaceMovieUpdate]]),
 *  decided from the two records ([[UpdatePlan.between]]) and applied to the side collections once the row is known present. */
private[movies] final case class UpdatePlan(patch: MovieRecordPatch, screenings: ScreeningsWrites,
                                  slots: Map[String, Option[SourceData]]) {
  def isEmpty: Boolean = patch.isEmpty && screenings.isEmpty && slots.isEmpty

  /** The slot rows to write, and the slot keys whose rows go. */
  def slotUpserts: Map[String, SourceData] = slots.collect { case (k, Some(sd)) => k -> sd }
  def slotDeletions: Seq[String]           = slots.collect { case (k, None) => k }.toSeq

  /** The side-collection deltas of an update whose row is present, every row stamped `at`: the update's one reading
   *  of the clock. */
  def applySideWrites(id: FilmId, sides: UpdateSides, at: java.time.Instant): WriteOutcome =
    WriteOutcome.all(
      sides.screenings.toSeq.flatMap(screenings.applyTo(_, id, at)) ++
      sides.slots.toSeq.flatMap(s => s.upsertSlots(id, slotUpserts, at) +: slotDeletions.map(s.deleteSlot(id, _))))
}

/** The stores an update writes and how it strips a record for `movies`: what [[UpdatePlan]] needs of the repository
 *  that applies it, so the Mongo store ([[WholeRecordUpsert]]) and the in-memory one decide an update by the same code. */
private[movies] trait UpdateSides {
  def screenings:      Option[ScreeningsRepository]
  def slots:           Option[SlotsRepository]
  def slotsForStorage: Map[Source, SourceData] => Map[Source, SourceData]
}

private[movies] object UpdatePlan {
  /** The three writes an update from `before` to `after` makes, each from the ORIGINAL records.
   *
   *  Showtime deltas and listing-key restamps → `screenings` (its authority under the split), only
   *  when a screenings repo is wired. Slot deltas → `movie_slots` (dual write): `slotsOf` drops
   *  showtimes itself, so a showtimes-only change yields no slot write and the two side collections
   *  stay independent.
   *
   *  The movies patch is diffed from the (split-stripped) records, so a showtimes-only change yields
   *  an EMPTY movies patch — movies stays put, no fat change event. When all three are empty the row
   *  already equals `after`: the write (and its no-op `$set` + change event) is skipped. "Present and
   *  up to date" is still success. With the slots split on, `movies` is not where slots live, so the
   *  patch must not carry them: `upsert` drops the embedded map once the slots land, and a later
   *  patch that still wrote `sourceData.<slot>` would resurrect it field by field and undo exactly
   *  the shrink this split exists for. Dropping it here means the embedded map simply goes stale —
   *  reads prefer `movie_slots` whenever a film has rows there, and fall back to that stale copy
   *  only for a film with none, which is the same already-correct value it had before. */
  def between(sides: UpdateSides, before: MovieRecord, after: MovieRecord): UpdatePlan = {
    import sides.{screenings, slots, slotsForStorage}
    val ops        = if screenings.isDefined then ScreeningsSplit.writesFor(before.data, after.data) else ScreeningsWrites.none
    val slotWrites = if slots.isDefined then SlotsRepository.slotOps(before.data, after.data) else Map.empty[String, Option[SourceData]]
    val rawPatch   = MovieRecordPatch.diff(before.copy(data = slotsForStorage(before.data)), after.copy(data = slotsForStorage(after.data)))
    UpdatePlan(if slots.isDefined then rawPatch.copy(data = Map.empty) else rawPatch, ops, slotWrites)
  }
}
