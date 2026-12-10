package services.review

/**
 * An answer's item id on the hand-built review pages it was imported from (CLAUDE.md, "Typed ids, not strings"): what keeps a
 * second import of one from adding it again.
 */
opaque type LegacyAnswerId = String

object LegacyAnswerId {
  def apply(value: String): LegacyAnswerId = value
  extension (id: LegacyAnswerId) def value: String = id
  given CanEqual[LegacyAnswerId, LegacyAnswerId] = CanEqual.derived
  given play.api.libs.json.Writes[LegacyAnswerId] = play.api.libs.json.Writes.of[String]
}
