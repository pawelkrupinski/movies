package models

/**
 * Read-only projection of one cinema's screenings of one film in one city —
 * one document per (film, city, cinema) in the `web_screenings` collection,
 * indexed by `city`.
 *
 * Holds ALL of that cinema's showtimes for the film, not just the future ones:
 * the web filters "future" at read time against the request clock, so the
 * document doesn't churn as the clock advances — it changes only when that
 * cinema's showtime set or deep-link actually changes. That's what keeps the
 * web's change-stream delta minimal: a single cinema's repertoire edit moves
 * exactly this one document.
 *
 * `_id` is `${filmId}|${city}|${cinema}`; `filmId` joins to
 * [[ResolvedMovie]]`._id`.
 *
 * `listingKeys` is the identity migration's dual write into the read model
 * (docs/design/identity-resolver.md §16): the serialised [[models.ListingKey]] of every
 * venue listing whose showtimes this row carries — sorted, and more than one where the venue's
 * slots of the film are unioned here. It is what lets the cutover key a served screening by
 * `(FilmId, ListingKey)` instead of by title. The web never reads it: its reads project it away
 * (`services.readmodel.ServedScreening`).
 */
case class CityScreening(
  _id:       ScreeningId,
  filmId:    CardId,
  // City.slug — the indexed query key ("show every screening in this city").
  city:      CitySlug,
  // Cinema.displayName — stable identity of the venue.
  cinema:    String,
  // The cinema's deep-link to this film, when it reports one.
  filmUrl:   Option[String],
  showtimes: Seq[Showtime],
  listingKeys: Seq[String] = Seq.empty
) derives CanEqual {
  /** Readable alias for the Mongo `_id`. */
  def id: ScreeningId = _id
}
