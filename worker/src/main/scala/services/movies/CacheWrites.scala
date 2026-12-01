package services.movies

import models.{FilmId, LeanRecords, MovieRecord, Source}

/** What [[CaffeineMovieCache]] decides about a write, over the rows it has read: whether another film holds the key, whether a
 *  failed write takes the cache back, whether a projected change can go as a patch, what a rating or slot update changes and
 *  so what, narrowed to the sources that moved, the repository is asked to write. Each answer is a value; the locks, Caffeine's
 *  compute and the writes that carry them out are [[CaffeineMovieCache]]'s and [[ResidentWrites]]'. Pure. */
object CacheWrites {

  /** The film that holds the key a write of `id` is aimed at, when it is another. */
  def heldByAnother(holder: Option[FilmId], id: FilmId): Option[FilmId] = holder.filter(_ != id)

  /** A write that FAILED, or that `movies` DECLINED because another document holds the key or tmdbId, leaves the cache as it was
   *  before it. */
  def restoresCache(outcome: WriteOutcome): Boolean = outcome.failed || outcome == WriteOutcome.IdentityHeld

  /** Only over the production storage split (showtimes held apart from slots: a store holding them inline compares slots
   *  showtime-blind, so a patch would not see a slot whose showtimes alone moved), and never a film changing TMDB id: that
   *  write's order against the other films' is the unique index's, which the whole write is ordered by. */
  def patchable(hasScreenings: Boolean, hasSlots: Boolean, before: MovieRecord, after: MovieRecord): Boolean =
    hasScreenings && hasSlots && before.tmdbId == after.tmdbId

  /** A before and after pair the repository diffs. */
  final case class Diff(before: MovieRecord, after: MovieRecord)

  /** The two records narrowed to `only`'s sources when given, as every diff the repository makes is per source. */
  def diffOf(before: MovieRecord, after: MovieRecord, only: Option[Set[Source]]): Diff =
    Diff(only.fold(before)(LeanRecords.only(before, _)), only.fold(after)(LeanRecords.only(after, _)))
}
