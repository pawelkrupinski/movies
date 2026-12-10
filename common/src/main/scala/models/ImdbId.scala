package models

/** A title's id at IMDb (`tt0133093`; CLAUDE.md, "Typed ids, not strings"). */
opaque type ImdbId = String

object ImdbId {
  def apply(value: String): ImdbId = value
  extension (id: ImdbId) def value: String = id
  given CanEqual[ImdbId, ImdbId] = CanEqual.derived
  given Ordering[ImdbId] = Ordering.String
}
