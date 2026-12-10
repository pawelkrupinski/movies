package models

/**
 * One of the site's own genres (CLAUDE.md, "Typed ids, not strings"; [[GenreNames]]): a stable key beside its name in each language.
 * TMDB's genres carry TMDB's own ids.
 */
opaque type GenreId = String

object GenreId {
  def apply(value: String): GenreId = value
  extension (id: GenreId) def value: String = id
  given CanEqual[GenreId, GenreId] = CanEqual.derived
  /** A JSON field holds it as the text it is. */
  given play.api.libs.json.Writes[GenreId] = play.api.libs.json.Writes.of[String]
}
