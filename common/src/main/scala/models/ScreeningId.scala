package models

/**
 * A read-model screening's `_id` (CLAUDE.md, "Typed ids, not strings"): one card at one venue in one city,
 * `<card>|<city>|<venue>`, made by `services.readmodel.ReadModelProjection.screeningId`. What a [[CityScreening]] is
 * written, deleted and healed by.
 */
opaque type ScreeningId = String

object ScreeningId {
  def apply(value: String): ScreeningId = value
  extension (id: ScreeningId) def value: String = id
  given CanEqual[ScreeningId, ScreeningId] = CanEqual.derived
  given Ordering[ScreeningId] = Ordering.String
  /** A JSON field holds it as the String it is (the read-model snapshot's documents). */
  given play.api.libs.json.Format[ScreeningId] = play.api.libs.json.Format.of[String]
}
