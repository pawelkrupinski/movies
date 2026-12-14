package services.cinemas.us

/** An Alamo Drafthouse cinema's id on its own schedule API (CLAUDE.md, "Typed ids, not strings"). */
opaque type AlamoCinemaId = String

object AlamoCinemaId {
  def apply(value: String): AlamoCinemaId = value
  extension (id: AlamoCinemaId) def value: String = id
  given CanEqual[AlamoCinemaId, AlamoCinemaId] = CanEqual.derived
}

/** An Alamo Drafthouse session's id on its own schedule API. */
opaque type AlamoSessionId = String

object AlamoSessionId {
  def apply(value: String): AlamoSessionId = value
  extension (id: AlamoSessionId) def value: String = id
  given CanEqual[AlamoSessionId, AlamoSessionId] = CanEqual.derived
}

/** An AMC showtime's id in its GraphQL schema. */
opaque type AmcShowtimeId = Long

object AmcShowtimeId {
  def apply(value: Long): AmcShowtimeId = value
  extension (id: AmcShowtimeId) def value: Long = id
  given CanEqual[AmcShowtimeId, AmcShowtimeId] = CanEqual.derived
}
