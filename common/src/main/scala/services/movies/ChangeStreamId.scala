package services.movies

/** One watched change stream, named for the collection it follows (`movies`, `screenings`, `movie_slots`): the key its
 *  resume position is kept under (CLAUDE.md, "Typed ids, not strings"). Stored as its raw string, the `_id` of its
 *  `change_stream_tokens` document. */
final case class ChangeStreamId(value: String) extends AnyVal derives CanEqual {
  override def toString: String = value
}
