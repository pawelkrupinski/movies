package models

/**
 * A person's id at IMDb (CLAUDE.md, "Typed ids, not strings"): `nm0000186`. A title's is an [[ImdbId]].
 */
opaque type ImdbPersonId = String

object ImdbPersonId {
  def apply(value: String): ImdbPersonId = value
  extension (id: ImdbPersonId) def value: String = id
  given CanEqual[ImdbPersonId, ImdbPersonId] = CanEqual.derived
}
