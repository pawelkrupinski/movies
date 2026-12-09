package services.movies

/** One watched change stream, named for the collection it follows (`movies`, `screenings`, `movie_slots`): the key its
 *  resume position is kept under (CLAUDE.md, "Typed ids, not strings"). An opaque String: the `_id` of its
 *  `change_stream_tokens` document. */
opaque type ChangeStreamId = String

object ChangeStreamId {
  def apply(value: String): ChangeStreamId = value
  extension (id: ChangeStreamId) def value: String = id
  given CanEqual[ChangeStreamId, ChangeStreamId] = CanEqual.derived
}
