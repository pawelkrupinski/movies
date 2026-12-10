package models

/**
 * A read-model card (CLAUDE.md, "Typed ids, not strings"): the `_id` a `web_movies` document is filed under, and the
 * `filmId` every `web_screenings` row of it names. A film's card is its own [[FilmId]]; a display-title variant split off
 * it is `<film>~<variant>` (`ReadModelProjection`). An opaque String: the documents, the share card's file name and a
 * film page's URL hold it unchanged.
 */
opaque type CardId = String

object CardId {
  def apply(value: String): CardId = value
  /** A film's own card: its id. */
  def of(film: FilmId): CardId = film.value
  extension (id: CardId) {
    def value: String = id
    /** The film the card shows: its id, the card's `~variant` aside. */
    def film: FilmId = FilmId(id.takeWhile(_ != '~'))
  }
  given CanEqual[CardId, CardId] = CanEqual.derived
  given Ordering[CardId] = Ordering.String
  /** A JSON field holds it as the String it is (the read-model snapshot's documents). */
  given play.api.libs.json.Format[CardId] = play.api.libs.json.Format.of[String]
}
