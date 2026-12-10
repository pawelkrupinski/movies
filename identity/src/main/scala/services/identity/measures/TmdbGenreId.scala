package services.identity.measures

/**
 * A genre's id at TMDB (CLAUDE.md, "Typed ids, not strings"; `/genre/movie/list`): 18 is Drama. The site's own genres are named
 * by `models.GenreNames` instead.
 */
opaque type TmdbGenreId = Int

object TmdbGenreId {
  def apply(value: Int): TmdbGenreId = value
  extension (id: TmdbGenreId) def value: Int = id
  given CanEqual[TmdbGenreId, TmdbGenreId] = CanEqual.derived
}
