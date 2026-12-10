package services.movies

/**
 * A side-collection row's `_id` (CLAUDE.md, "Typed ids, not strings"): one film's one cinema slot, in `screenings` and
 * `movie_slots` alike, so the two rows of a slot share it. Made by [[SlotKeyed.idOf]] and taken apart by
 * [[SlotKeyed.filmIdOf]] and [[SlotKeyed.slotKeyOf]]. A change of a whole film's rows is named by the film's id alone.
 */
opaque type SideRowId = String

object SideRowId {
  def apply(value: String): SideRowId = value
  extension (id: SideRowId) def value: String = id
  given CanEqual[SideRowId, SideRowId] = CanEqual.derived
  given Ordering[SideRowId] = Ordering.String
}
