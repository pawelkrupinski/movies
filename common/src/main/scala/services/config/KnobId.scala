package services.config

/**
 * A registered knob's `_id` (CLAUDE.md, "Typed ids, not strings"): the app publishing it and its key, `worker|KINOWO_B`.
 */
opaque type KnobId = String

object KnobId {
  def apply(value: String): KnobId = value
  extension (id: KnobId) def value: String = id
  given CanEqual[KnobId, KnobId] = CanEqual.derived
  given Ordering[KnobId] = Ordering.String
}
