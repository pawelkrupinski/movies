package models

/** A person's id at The Movie DB (`/person/{id}`), apart from a film's ([[TmdbId]]): both are numbers of one range. */
opaque type TmdbPersonId = Int

object TmdbPersonId {
  def apply(value: Int): TmdbPersonId = value
  extension (id: TmdbPersonId) def value: Int = id
  given CanEqual[TmdbPersonId, TmdbPersonId] = CanEqual.derived
  given Ordering[TmdbPersonId] = Ordering.Int
}
