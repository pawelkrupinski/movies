package models

/** A film's id at Filmweb, as its page's address ends in it ([[FilmwebPages]]; CLAUDE.md, "Typed ids, not strings"). */
opaque type FilmwebId = Int

object FilmwebId {
  def apply(value: Int): FilmwebId = value
  extension (id: FilmwebId) def value: Int = id
  given CanEqual[FilmwebId, FilmwebId] = CanEqual.derived
}
