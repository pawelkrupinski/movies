package services.schedule

/** One occurrence of a recurring job, `<job>@<window start>` ([[OccurrenceKey.at]]): what a cluster-wide claim is taken on
 *  (CLAUDE.md, "Typed ids, not strings"). An opaque String: the claim document's `_id` holds it unchanged. */
opaque type OccurrenceId = String

object OccurrenceId {
  def apply(value: String): OccurrenceId = value
  extension (id: OccurrenceId) def value: String = id
  given CanEqual[OccurrenceId, OccurrenceId] = CanEqual.derived
}
