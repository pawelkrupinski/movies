package models

import tools.SortedIntSet

/**
 * A film's id at The Movie DB (CLAUDE.md, "Typed ids, not strings"): what a `movies` row is resolved to, every TMDB read
 * is asked by, and the identity model's films are keyed by -- a film TMDB has no record of standing under a NEGATIVE id
 * of another source (`services.identity.measures.FallbackIds`). A person of TMDB's is a [[TmdbPersonId]].
 */
opaque type TmdbId = Int

object TmdbId {
  def apply(value: Int): TmdbId = value
  extension (id: TmdbId) def value: Int = id
  given CanEqual[TmdbId, TmdbId] = CanEqual.derived
  given Ordering[TmdbId] = Ordering.Int
  /** Many films' ids held unboxed, ascending ([[tools.SortedIntSet]]). */
  opaque type Ascending <: Set[TmdbId] = SortedIntSet
  object Ascending {
    def from(ids: IterableOnce[TmdbId]): Ascending = SortedIntSet.from(ids)
    extension (ids: Ascending) def ascending: Seq[TmdbId] = ids.ascending
  }
  /** A JSON field holds it as the number it is. */
  given play.api.libs.json.Format[TmdbId] = play.api.libs.json.Format.of[Int]
}
